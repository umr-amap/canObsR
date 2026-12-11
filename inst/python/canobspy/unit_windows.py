"""
Unit windows: a square image of each tree crown on each orthomosaic of a series, with the outline of the crown,
for the labelling of phenophases (canobsR::extract_unit_windows()).

Written for long series (tens of mosaics of several GB, thousands of crowns):
  * only the window of each crown is read (windowed read of GDAL, resampled by GDAL to the size of the image, with
    the overviews of the mosaic when it has some), never the whole mosaic;
  * the crowns are sorted in space and processed in groups of neighbours (one group = one mosaic and `chunk`
    crowns): the blocks of the mosaic read for a crown serve its neighbours (cache of GDAL);
  * the groups run in parallel processes; the outlines are sent once to each process, not with each group;
  * the windows already made are found by listing each output folder once (not one test per file): running the
    function again only makes the missing windows (new dates, new crowns);
  * an image is written under a temporary name, then renamed: an interruption never leaves a truncated image that
    a later run would take as made.
"""
import math
import os
import re
import sys
import time

import numpy as np

from .align import DATE_RE

MOSAIC_KEYS = ('epoch', 'date', 'year', 'drone', 'mosaic')
EPOCH_RE = re.compile(DATE_RE.pattern + r'(?:_([A-Za-z0-9-]+))?$')     # <site>_<YYYYMMDD>[_<drone>]
LEGACY_DOCK = 'dockStation'
FORMATS = {'jpeg': ('JPEG', '.jpeg'), 'jpg': ('JPEG', '.jpg'), 'png': ('PNG', '.png')}
STATUSES = ('done', 'no data', 'exists', 'failed')


def log(*a):
    print(*a, flush=True)


# ---------------------------------------------------------------------------------------------------- mosaics

def mosaic_fields(stem):
    """
    Fields of a mosaic name for the layout: {'mosaic', 'epoch', 'date', 'year', 'drone'}; None without a date.
    Names of canobsR: <site>_<YYYYMMDD>[_<drone>] (epoch = date[_drone]); other names: the first date YYYYMMDD.
    Names before canobsR 1.0: a date 99YYMMDD is a flight of the dock station on 20YYMMDD (drone 'dockStation').
    """
    m = EPOCH_RE.search(stem)
    if m:
        date, drone = ''.join(m.groups()[:3]), m.group(4) or ''
    else:
        m = DATE_RE.search(stem)
        if not m:
            return None
        date, drone = ''.join(m.groups()), ''
    if date.startswith('99') and not drone:          # names before canobsR 1.0: 99YYMMDD = dock station, 20YYMMDD
        date, drone = '20' + date[2:], LEGACY_DOCK
    return {'mosaic': stem, 'epoch': date + ('_' + drone if drone else ''), 'date': date, 'year': date[:4],
            'drone': drone}


def list_mosaics(mosaics_dir, date_from=None, date_to=None, epochs=None, pattern=None):
    """
    Dated mosaics of a folder (.tif; pattern: regular expression the file names must match), filtered, sorted by
    date: (list of dicts with 'path', number before the filters of dates and epochs).
    """
    if not os.path.isdir(mosaics_dir):
        raise FileNotFoundError(f'Folder not found: {mosaics_dir}')
    out, undated = [], []
    for f in sorted(os.listdir(mosaics_dir)):
        if not f.lower().endswith(('.tif', '.tiff')) or (pattern and not re.search(pattern, f)):
            continue
        fl = mosaic_fields(os.path.splitext(f)[0])
        if fl is None:
            undated.append(f)
            continue
        fl['path'] = os.path.join(mosaics_dir, f)
        out.append(fl)
    if undated:
        log(f'Ignored (no date YYYYMMDD in the name): {", ".join(undated)}')
    n_all = len(out)
    if date_from:
        out = [m for m in out if m['date'] >= date_from]
    if date_to:
        out = [m for m in out if m['date'] <= date_to]
    if epochs:
        keep = set(epochs)
        out = [m for m in out if m['epoch'] in keep or m['mosaic'] in keep]
    return sorted(out, key=lambda m: (m['date'], m['epoch'], m['mosaic'])), n_all


def _fill(template, m):
    for k in MOSAIC_KEYS:
        template = template.replace('{' + k + '}', m[k])
    return template


# ---------------------------------------------------------------------------------------------------- crowns

def _srs(wkt):
    if not wkt:
        return None
    from osgeo import osr
    s = osr.SpatialReference()
    s.ImportFromWkt(wkt)
    s.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    return s


def crown_shapes(wkt, buffer=10, src=None, dst=None):
    """
    For each crown (WKT polygon or multipolygon): its square window (x0, y1 = top left corner, side: the longest
    side of the bounding box + 2 x buffer, centred on the crown) and its rings, in the system of the mosaic (dst).
    """
    from osgeo import ogr, osr
    ct = osr.CoordinateTransformation(src, dst) if src is not None and dst is not None and not src.IsSame(dst) else None
    shapes = []
    for w in wkt:
        g = ogr.CreateGeometryFromWkt(w)
        if ct is not None:
            g.Transform(ct)
        minx, maxx, miny, maxy = g.GetEnvelope()
        side = max(maxx - minx, maxy - miny) + 2 * buffer
        cx, cy = (minx + maxx) / 2, (miny + maxy) / 2
        polys = [g] if ogr.GT_Flatten(g.GetGeometryType()) == ogr.wkbPolygon else \
            [g.GetGeometryRef(j) for j in range(g.GetGeometryCount())]
        rings = []
        for p in polys:
            for j in range(p.GetGeometryCount()):
                pts = p.GetGeometryRef(j).GetPoints() or []
                rings.append((j == 0, np.array([q[:2] for q in pts], dtype=np.float64)))
        shapes.append({'x0': cx - side / 2, 'y1': cy + side / 2, 'side': side, 'rings': rings})
    return shapes


# ---------------------------------------------------------------------------------------------------- rendering
# (in the worker processes: state set once by _init())

_W = {}
_FONTS = {}


def _init(shapes, labels, settings, report=None):
    """report: a queue of the main process (put) or a function, told every few windows how many were made."""
    from osgeo import gdal
    gdal.UseExceptions()
    gdal.SetCacheMax(int(settings['cache_mb']) * 1024 * 1024)
    _W.update(shapes=shapes, labels=labels, s=settings, t_read=0.0,
              report=getattr(report, 'put', report))


def _font(px):
    from PIL import ImageFont
    px = int(px)
    if px not in _FONTS:
        try:
            _FONTS[px] = ImageFont.load_default(size=px)      # Pillow >= 10.1 (scalable)
        except TypeError:
            _FONTS[px] = ImageFont.load_default()
    return _FONTS[px]


class _Source:
    """A mosaic open for windowed reads: bands R, G, B (+ alpha), values of no data."""

    def __init__(self, path, background):
        from osgeo import gdal
        from .align import nodata_of
        self.ds = gdal.Open(path)
        self.gt = self.ds.GetGeoTransform()
        if abs(self.gt[2]) > 0 or abs(self.gt[4]) > 0:
            raise ValueError(f'{path}: rotated rasters are not supported')
        if self.ds.RasterCount < 3:
            raise ValueError(f'{path}: {self.ds.RasterCount} band(s), an RGB mosaic has at least 3')
        self.W, self.H = self.ds.RasterXSize, self.ds.RasterYSize
        self.bands = [1, 2, 3]
        if self.ds.RasterCount >= 4 and self.ds.GetRasterBand(4).GetColorInterpretation() == gdal.GCI_AlphaBand:
            self.bands.append(4)
        nd = nodata_of(self.ds.GetRasterBand(1))
        self.empty = sorted(set(background) | ({nd} if nd is not None else set()))
        self.byte = self.ds.GetRasterBand(1).DataType == gdal.GDT_Byte


def _to_byte(rgb, valid):
    """Bands other than 8 bits (16 bits, float): stretched between the percentiles 2 and 98 of the valid pixels."""
    x = rgb[:, valid] if valid.any() else rgb.reshape(3, -1)
    lo, hi = (np.nanpercentile(x, [2, 98]) if x.size else (0, 1))
    hi = hi if hi > lo else lo + 1
    return np.clip((rgb.astype(np.float32) - lo) / (hi - lo) * 255, 0, 255).astype(np.uint8)


def _header(img, title, s):
    """Image with a white band above it, with the title (shrunk to the width)."""
    if not s['header']:
        return img
    from PIL import Image, ImageDraw
    hh = s['header_px']
    out = Image.new('RGB', (img.width, img.height + hh), (255, 255, 255))
    out.paste(img, (0, hh))
    d = ImageDraw.Draw(out)
    px = s['font_px']
    while px > 8 and d.textlength(title, font=_font(px)) > img.width - 12:
        px -= 1
    d.text((6, max(0, (hh - px) // 2 - 1)), title, fill=(0, 0, 0), font=_font(px))
    return out


def _save(img, out, s, comment):
    tmp = out + '.part'
    if s['pil_format'] == 'JPEG':
        img.save(tmp, 'JPEG', quality=int(s['quality']), comment=comment.encode('utf-8'))
    else:
        from PIL import PngImagePlugin
        info = PngImagePlugin.PngInfo()
        info.add_text('Description', comment)
        img.save(tmp, 'PNG', pnginfo=info)
    os.replace(tmp, out)


def _no_data(out, w, h, title, s, comment):
    if s['no_data'] == 'skip':
        return 'no data'
    from PIL import Image, ImageDraw
    img = Image.new('RGB', (w, h), (235, 235, 235))
    d = ImageDraw.Draw(img)
    f = _font(max(12, w // 9))
    x0, y0, x1, y1 = d.textbbox((0, 0), 'NO DATA', font=f)
    d.text(((w - (x1 - x0)) / 2 - x0, (h - (y1 - y0)) / 2 - y0), 'NO DATA', fill=(220, 0, 0), font=f)
    _save(_header(img, title, s), out, s, comment + '; no data')
    return 'no data'


def render(src, shape, label, head, out, s):
    """
    Writes the unit window of one crown on one mosaic: (status, fraction of the crown covered by mosaic pixels).
    The window is read at the size of the image (GDAL resamples: average when reducing, bilinear when enlarging).
    """
    from osgeo import gdal
    from PIL import Image, ImageDraw
    size, gt = s['size'], src.gt
    px0 = math.floor((shape['x0'] - gt[0]) / gt[1] + 1e-9)
    px1 = math.ceil((shape['x0'] + shape['side'] - gt[0]) / gt[1] - 1e-9)
    py0 = math.floor((shape['y1'] - gt[3]) / gt[5] + 1e-9)
    py1 = math.ceil((shape['y1'] - shape['side'] - gt[3]) / gt[5] - 1e-9)
    nx, ny = max(1, px1 - px0), max(1, py1 - py0)
    scale = size / nx
    w, h = size, max(1, round(ny * scale))
    gx0, gy0 = gt[0] + px0 * gt[1], gt[3] + py0 * gt[5]
    title = f'{head} | {label} | {shape["side"]:.0f} m'
    hh = s['header_px'] if s['header'] else 0
    comment = (f'canobsR unit window ({s["versions"]}); mosaic: {src.ds.GetDescription()}; crown: {label}; '
               f'geotransform of the map: ({gx0:.3f}, {nx * gt[1] / w:.6f}, 0, {gy0:.3f}, 0, {ny * gt[5] / h:.6f}), '
               f'map below a header of {hh} px')
    cx0, cx1, cy0, cy1 = max(px0, 0), min(px1, src.W), max(py0, 0), min(py1, src.H)
    if cx1 <= cx0 or cy1 <= cy0:                                    # outside the mosaic
        return _no_data(out, w, h + 0, title, s, comment), 0.0
    bx0, by0 = round((cx0 - px0) * scale), round((cy0 - py0) * scale)
    bw = max(1, min(w - bx0, round((cx1 - cx0) * scale)))
    bh = max(1, min(h - by0, round((cy1 - cy0) * scale)))
    alg = gdal.GRIORA_Average if scale < 1 else gdal.GRIORA_Bilinear
    t0 = time.perf_counter()
    arr = src.ds.ReadAsArray(cx0, cy0, cx1 - cx0, cy1 - cy0, buf_xsize=bw, buf_ysize=bh, band_list=src.bands,
                             resample_alg=alg)
    _W['t_read'] = _W.get('t_read', 0.0) + time.perf_counter() - t0
    rgb = arr[:3]
    valid = np.ones((bh, bw), bool)
    for v in src.empty:
        valid &= ~((rgb[0] == v) & (rgb[1] == v) & (rgb[2] == v))
    if len(src.bands) == 4:
        valid &= arr[3] > 127
    if not src.byte:
        rgb = _to_byte(rgb, valid)
    canvas = np.full((h, w, 3), 255, np.uint8)
    canvas[by0:by0 + bh, bx0:bx0 + bw] = np.moveaxis(rgb, 0, -1)
    vmask = np.zeros((h, w), bool)
    vmask[by0:by0 + bh, bx0:bx0 + bw] = valid

    # crown in pixels of the image; fraction of it covered by mosaic pixels
    sx, sy = scale / gt[1], scale / gt[5]
    rings = [(ext, [(float(x), float(y)) for x, y in zip((r[:, 0] - gx0) * sx, (r[:, 1] - gy0) * sy)])
             for ext, r in shape['rings'] if len(r) >= 3]
    mask = Image.new('L', (w, h), 0)
    dm = ImageDraw.Draw(mask)
    for ext, pts in rings:                                  # exterior, then its holes, polygon after polygon
        dm.polygon(pts, fill=1 if ext else 0)
    m = np.asarray(mask, bool)
    if not m.any():                                         # crown smaller than a pixel of the image
        c = rings[0][1] if rings else [(w / 2, h / 2)]
        i, j = int(np.mean([p[1] for p in c])), int(np.mean([p[0] for p in c]))
        if 0 <= i < h and 0 <= j < w:
            m[i, j] = True
    cov = float((m & vmask).sum() / max(1, m.sum()))
    if cov <= 0 or cov < s['min_coverage']:
        return _no_data(out, w, h, title, s, comment), cov

    img = Image.fromarray(canvas)
    d = ImageDraw.Draw(img)
    for ext, pts in rings:
        d.line(pts + [pts[0]], fill=tuple(s['outline']), width=int(s['outline_width']), joint='curve')
    _save(_header(img, title, s), out, s, comment)
    return 'done', cov


def _run_task(task, every=5):
    """
    One group: one mosaic, neighbouring crowns.
    Returns (mosaic index, [(crown, status, coverage, message)], seconds reading the mosaic, seconds in all).
    """
    t_task = time.perf_counter()
    _W['t_read'] = 0.0
    s, shapes, labels, report = _W['s'], _W['shapes'][task['proj']], _W['labels'], _W.get('report')
    try:
        src = _Source(task['path'], s['background'])
    except Exception as e:  # noqa: BLE001 - reported for each window of the group
        return (task['k'], [(i, 'failed', None, f'{type(e).__name__}: {e}') for i, _ in task['items']], 0.0,
                time.perf_counter() - t_task)
    res, unreported = [], 0
    for i, out in task['items']:
        try:
            st, cov = render(src, shapes[i], labels[i], task['head'], out, s)
            res.append((i, st, round(cov, 3), ''))
        except Exception as e:  # noqa: BLE001 - reported, next crown
            res.append((i, 'failed', None, f'{type(e).__name__}: {e}'))
        unreported += 1
        if report is not None and unreported >= every:
            report(unreported)
            unreported = 0
    return task['k'], res, _W['t_read'], time.perf_counter() - t_task


# ---------------------------------------------------------------------------------------------------- series

def mosaic_info(path):
    """Structure of a mosaic: size, resolution, blocks (tiled or whole rows), compression, overviews, file size."""
    from osgeo import gdal
    ds = gdal.Open(path)
    b = ds.GetRasterBand(1)
    gt = ds.GetGeoTransform()
    W, H = ds.RasterXSize, ds.RasterYSize
    bx, by = b.GetBlockSize()
    nb = min(ds.RasterCount, 4)
    bps = gdal.GetDataTypeSize(b.DataType) // 8
    comp = ds.GetMetadataItem('COMPRESSION', 'IMAGE_STRUCTURE') or ''
    try:
        gb = os.path.getsize(path) / 2 ** 30
    except OSError:
        gb = None
    return {'W': W, 'H': H, 'bands': ds.RasterCount, 'res': abs(gt[1]), 'block': (bx, by),
            'striped': bx >= W and W > 4096, 'compression': comp, 'overviews': b.GetOverviewCount(), 'gb': gb,
            'row_bytes': W * nb * bps, 'proj': ds.GetProjection(),
            'extent': (gt[0], gt[3] + H * gt[5], gt[0] + W * gt[1], gt[3])}


def _describe(i):
    return (f'{i["W"]} x {i["H"]} px, {100 * i["res"]:.1f} cm, {i["bands"]} bands'
            + (f', {i["gb"]:.1f} GB' if i['gb'] is not None else '')
            + f', blocks {i["block"][0]} x {i["block"][1]}' + (' (not tiled)' if i['striped'] else ' (tiled)')
            + f', {i["compression"] or "no compression"}, {i["overviews"] or "no"} overview(s)')


def _existing(dirs, n_threads=16):
    """{folder: set of its file names}, folders listed in parallel (network drives: the latency dominates)."""
    from concurrent.futures import ThreadPoolExecutor

    def ls(d):
        try:
            return d, set(os.listdir(d))
        except OSError:
            return d, set()
    with ThreadPoolExecutor(max_workers=max(1, min(n_threads, len(dirs)))) as ex:
        return dict(ex.map(ls, dirs))


def _fmt_min(sec):
    return f'{sec / 60:.1f} min' if sec < 600 else f'{sec / 3600:.1f} h' if sec > 5400 else f'{sec / 60:.0f} min'


def extract_series(mosaics_dir, out_dir, wkt, paths, labels, crs=None, date_from=None, date_to=None, epochs=None,
                   pattern=None,
                   buffer=10, size=800, format='jpeg', quality=90, header=True, outline=(255, 0, 0),
                   outline_width=2, no_data='image', min_coverage=0, background=(255, 0), overwrite=False,
                   n_cores='auto', chunk=200, cache_mb=256, progress_every=30, provenance=None):
    """
    Unit windows of the crowns (wkt: polygons in the system `crs`) on the dated mosaics of mosaics_dir.
    paths[i]: file of crown i relative to out_dir, without extension, '/' between folders, with the fields of the
    mosaic still to replace ({epoch}, {date}, {year}, {drone}, {mosaic}); labels[i]: text of the crown in the title.
    Returns {'mosaics': [...], 'status': [...], 'coverage': [...], 'ext': ...}: status and coverage of each window,
    mosaic after mosaic (all the crowns of the first mosaic, then of the second, ...).
    """
    from osgeo import gdal
    from . import provenance as prov
    from .align import srs_name
    from .resources import auto_workers, with_fewer_processes
    gdal.UseExceptions()
    t_start = time.time()
    if format not in FORMATS:
        raise ValueError(f'format must be one of {", ".join(FORMATS)}, not "{format}"')
    if no_data not in ('image', 'skip'):
        raise ValueError(f'no_data must be "image" or "skip", not "{no_data}"')
    if isinstance(wkt, str):
        wkt, paths, labels = [wkt], [paths], [labels]
    n = len(wkt)
    if not n or not (len(paths) == len(labels) == n):
        raise ValueError('No crown, or crowns, paths and labels of different lengths')
    mosaics, n_all = list_mosaics(mosaics_dir, date_from, date_to, epochs, pattern)
    if not mosaics:
        raise ValueError(f'No mosaic to process in {mosaics_dir}: {n_all} dated mosaic(s) (.tif'
                         + (f' matching "{pattern}"' if pattern else '') + '), none in the dates or epochs asked')
    pil_format, ext = FORMATS[format]
    log(f'{len(mosaics)} mosaics' + (f' (of {n_all})' if len(mosaics) < n_all else '')
        + f' ({mosaics[0]["date"]} to {mosaics[-1]["date"]}) x {n} crowns = {len(mosaics) * n} unit windows'
        + f' -> {out_dir}')

    # 1. files of the windows: all different
    win = sys.platform == 'win32'
    outs, seen = [], {}
    for k, m in enumerate(mosaics):
        row = []
        for i, p in enumerate(paths):
            rel = _fill(p, m) + ext
            key = rel.lower() if win else rel
            if key in seen:
                i2, k2 = seen[key]
                same = mosaics[k2]['epoch'] == m['epoch']
                raise ValueError(f'Two windows would be the same file "{rel}" (mosaics {mosaics[k2]["mosaic"]} and '
                                 f'{m["mosaic"]}): ' + (
                                     'two mosaics of the same epoch. If the folder holds several versions of each '
                                     'mosaic, keep one with the option pattern (e.g. pattern = "_aligned_local\\.tif$"'
                                     '); otherwise put {mosaic} in the layout.' if same else
                                     'the layout must tell the mosaics apart. Put {epoch} (date and drone) or '
                                     '{mosaic} in it, not only {date} or {year}.'))
            seen[key] = (i, k)
            row.append(os.path.join(out_dir, *rel.split('/')))
        outs.append(row)
    del seen

    # 2. windows already made (one listing per folder)
    status = [[None] * n for _ in mosaics]
    coverage = [[None] * n for _ in mosaics]
    dirs = sorted({os.path.dirname(o) for row in outs for o in row})
    if not overwrite:
        t0 = time.time()
        have = _existing(dirs)
        n_exist = 0
        for k, row in enumerate(outs):
            for i, o in enumerate(row):
                if os.path.basename(o) in have.get(os.path.dirname(o), ()):
                    status[k][i] = 'exists'
                    n_exist += 1
        log(f'Already made: {n_exist} windows (listing of {len(dirs)} folders: {time.time() - t0:.0f} s)')
    todo = {k: [i for i in range(n) if status[k][i] is None] for k in range(len(mosaics))}
    todo = {k: v for k, v in todo.items() if v}
    total = sum(len(v) for v in todo.values())
    if not total:
        log('Nothing to do: all the windows exist (overwrite = TRUE to make them again).')
        return _result(mosaics, status, coverage, ext)
    for d in sorted({os.path.dirname(outs[k][i]) for k, v in todo.items() for i in v}):
        os.makedirs(d, exist_ok=True)

    # 3. structure of the mosaics, outlines in the system of each mosaic
    crown_srs = _srs(crs)
    shapes, extents, infos = {}, {}, {}
    for k in todo:
        info = mosaic_info(mosaics[k]['path'])
        infos[k] = info
        extents[k] = info['extent']
        proj = mosaics[k]['proj'] = info['proj']
        if proj not in shapes:
            dst = _srs(proj)
            if crown_srs is None or dst is None:
                log(f'    {"crowns" if crown_srs is None else mosaics[k]["mosaic"]} without coordinate system: '
                    f'taken as in the system of the {"mosaics" if crown_srs is None else "crowns"}')
            elif not crown_srs.IsSame(dst):
                log(f'    crowns reprojected from {srs_name(crown_srs)} to {srs_name(dst)} ({mosaics[k]["mosaic"]})')
            shapes[proj] = crown_shapes(wkt, buffer, crown_srs, dst)
    k0 = next(iter(todo))
    log('Mosaics: ' + _describe(infos[k0]) + (f' ({mosaics[k0]["mosaic"]})' if len(todo) > 1 else ''))
    striped = [k for k in todo if infos[k]['striped']]
    max_side = max(s_['side'] for sh in shapes.values() for s_ in sh)
    if striped:
        # a window reads whole rows: the cache must hold the rows of the tallest window, so that the next crowns
        # (sorted from top to bottom) find them in memory instead of reading them again
        need = max(infos[k]['row_bytes'] * (max_side / infos[k]['res'] + infos[k]['block'][1]) for k in striped)
        cache_mb = max(int(cache_mb), min(6144, int(need * 1.3 / 2 ** 20) + 64))
        log(f'    {len(striped)} of the {len(todo)} mosaics are not tiled (blocks of whole rows): each window reads '
            f'whole rows of the mosaic. The crowns are read from top to bottom, with a cache of {cache_mb} MB per '
            f'process. With all the crowns of a site the whole mosaic is read anyway; for a few crowns (a '
            f'species, some ids), tiled mosaics would be read much faster.')
    for k in todo:                                   # a mosaic that no crown touches: wrong system, other site?
        sh, (xmin, ymin, xmax, ymax) = shapes[mosaics[k]['proj']], extents[k]
        if not any(s['x0'] < xmax and s['x0'] + s['side'] > xmin and s['y1'] > ymin and s['y1'] - s['side'] < ymax
                   for s in sh):
            log(f'    WARNING: no crown on {mosaics[k]["mosaic"]} (all its windows will be "no data"): check that '
                f'the crowns and the mosaic are of the same site and in the right coordinate system')

    # 4. groups of neighbouring crowns: rows from top to bottom (untiled mosaics), or squares of 50 m (tiled)
    first = shapes[mosaics[k0]['proj']]
    rank_rows = {i: r for r, i in enumerate(sorted(range(n), key=lambda i: (-first[i]['y1'], first[i]['x0'])))}
    rank_tiles = {i: r for r, i in enumerate(sorted(range(n), key=lambda i: (-math.floor(first[i]['y1'] / 50),
                                                                              first[i]['x0'])))}
    per_worker = 0.35 + cache_mb / 1024
    n_workers, why = auto_workers(per_worker, n_cores, 'auto', cap=16 if n_cores in (None, 'auto') else None)
    group = max(20, min(int(chunk), math.ceil(total / (3 * max(1, n_workers)))))   # enough groups for all processes
    tasks = []
    for k, items in todo.items():
        m = mosaics[k]
        head = f'{m["date"][:4]}-{m["date"][4:6]}-{m["date"][6:]}' + (f' {m["drone"]}' if m['drone'] else '')
        items = sorted(items, key=(rank_rows if infos[k]['striped'] else rank_tiles).get)
        for c in range(0, len(items), group):
            tasks.append({'k': k, 'path': m['path'], 'proj': m['proj'], 'head': head,
                          'items': [(i, outs[k][i]) for i in items[c:c + group]]})
    n_workers = min(n_workers, len(tasks))
    settings = {'size': int(size), 'header': bool(header), 'header_px': max(20, round(size * 0.045)),
                'outline': [int(x) for x in outline], 'outline_width': int(outline_width), 'no_data': no_data,
                'min_coverage': float(min_coverage), 'background': [int(x) for x in background],
                'pil_format': pil_format, 'quality': int(quality), 'cache_mb': int(cache_mb),
                'versions': prov.text(provenance)}
    settings['font_px'] = round(settings['header_px'] * 0.62)

    # 5. rendering in parallel; progress from the processes every few windows
    n_mos = len(todo)
    log(f'To make: {total} windows on {n_mos} mosaics, in {len(tasks)} groups of up to {group} crowns; '
        f'processes: {why}')
    left = {k: len(v) for k, v in todo.items()}
    counts = {k: dict.fromkeys(STATUSES, 0) for k in todo}
    st = {'done': 0, 'seen': 0, 'mosaics': 0, 't_run': time.time(), 't_last': time.time(), 'errors': 0,
          't_read': 0.0, 't_work': 0.0}

    def progress_line(force=False):
        now = time.time()
        if not force and now - st['t_last'] < progress_every:
            return
        p = max(st['done'], st['seen'])
        rate = p / max(1e-6, now - st['t_run'])
        eta = (total - p) / rate if rate > 0 else 0
        log(f'    {p}/{total} windows ({100 * p / total:.0f} %), {rate * 60:.0f} per min'
            + (f', remaining about {_fmt_min(eta)}' if p and p < total else ''))
        st['t_last'] = now

    def tick(n_):
        st['seen'] += n_
        progress_line()

    def on_result(k, res, t_read, t_task):
        st['t_read'] += t_read
        st['t_work'] += t_task
        for i, s_, cov, msg in res:
            status[k][i], coverage[k][i] = s_, cov
            counts[k][s_] += 1
            if s_ == 'failed':
                st['errors'] += 1
                if st['errors'] <= 10:
                    log(f'    FAILED: {os.path.basename(outs[k][i])}: {msg}')
                elif st['errors'] == 11:
                    log('    (next failures: in the result table)')
        left[k] -= len(res)
        st['done'] += len(res)
        if left[k] == 0:
            st['mosaics'] += 1
            c = counts[k]
            p = st['done']
            rate = p / max(1e-6, time.time() - st['t_run'])
            log(f'[{st["mosaics"]}/{n_mos}] {mosaics[k]["mosaic"]}: {c["done"]} windows'
                + (f', {c["no data"]} no data' if c['no data'] else '')
                + (f', {c["failed"]} FAILED' if c['failed'] else '')
                + (f'; total {100 * p / total:.0f} %, remaining about {_fmt_min((total - p) / rate)}'
                   if p < total else ''))
            st['t_last'] = time.time()
        else:
            progress_line()

    def run(nw):
        pending = [t for t in tasks if not t.get('finished')]
        if nw <= 1:
            _init(shapes, labels, settings, tick)
            for t in pending:
                on_result(*_run_task(t))
                t['finished'] = True
            return
        import multiprocessing
        import queue as queue_mod
        from concurrent.futures import FIRST_COMPLETED, ProcessPoolExecutor, wait
        ctx = multiprocessing.get_context()
        q = ctx.Queue()

        def drain():
            while True:
                try:
                    st['seen'] += q.get_nowait()
                except queue_mod.Empty:
                    return
        st['seen'] = st['done']
        with ProcessPoolExecutor(max_workers=nw, mp_context=ctx, initializer=_init,
                                 initargs=(shapes, labels, settings, q)) as ex:
            futs = {ex.submit(_run_task, t): t for t in pending}
            left_f = set(futs)
            while left_f:
                done, left_f = wait(left_f, timeout=2, return_when=FIRST_COMPLETED)
                drain()
                for f in done:
                    on_result(*f.result())
                    futs[f]['finished'] = True
                progress_line()

    with_fewer_processes(run, n_workers, log, what='Unit windows')
    tot = {s_: sum(c[s_] for c in counts.values()) for s_ in STATUSES}
    log(f'{tot["done"]} unit windows made' + (f', {tot["no data"]} no data' if tot['no data'] else '')
        + (f', {tot["failed"]} FAILED' if tot['failed'] else '')
        + f' in {_fmt_min(time.time() - t_start)} -> {out_dir}'
        + (f' (reading the mosaics: {100 * st["t_read"] / st["t_work"]:.0f} % of the time of the processes)'
           if st['t_work'] > 0 else ''))
    return _result(mosaics, status, coverage, ext)


def _result(mosaics, status, coverage, ext):
    return {'mosaics': [{k: m[k] for k in ('mosaic', 'epoch', 'date', 'year', 'drone', 'path')} for m in mosaics],
            'status': [s for row in status for s in row], 'coverage': [c for row in coverage for c in row],
            'ext': ext}
