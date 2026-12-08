"""
Co-registration of a series of orthomosaics with AROSICS: local (grid of tie points, COREG_LOCAL) or global (one
shift for the whole mosaic, COREG).

Each mosaic (target) is aligned on a reference, at its own resolution; the reference is first aggregated to a
coarse resolution (0.5 m by default) and converted to grey (mean of the RGB bands): at 5 cm the result is
practically the same, and the computation is many times faster. Three ways to choose the reference:

  previous  the last mosaic already aligned (in time) that covers enough of the site (min_ref_coverage of the
            largest mosaic); the first mosaic is the anchor of the series (or is aligned on `reference` if given);
  fixed     one raster for all the mosaics (an RGB mosaic, or a single-band raster such as a lidar model);
  nearest   in a folder of dated rasters (date YYYYMMDD in the file name): the one closest in time (before or after).

A journal (align_journal.csv) records each mosaic as soon as it is aligned: running align_series() again resumes
where it stopped, and retries the failed mosaics.
"""
import csv
import os
import re
import shutil
import sys
import time

DATE_RE = re.compile(r'(?<!\d)(\d{4})(0[1-9]|1[0-2])(0[1-9]|[12]\d|3[01])(?!\d)')
GTIFF_OPTIONS = ['COMPRESS=LZW', 'BIGTIFF=IF_SAFER', 'TILED=YES']
JOURNAL_FIELDS = ['epoch', 'date', 'chunk', 'file', 'reference', 'transform_from', 'method', 'status', 'n_candidates',
                  'n_points', 'rejected_pct', 'reliability', 'shift_x_m', 'shift_y_m', 'shift_max_m', 'coverage_ha',
                  'seconds', 'message', 'dem', 'versions']
QUALITY_FIELDS = ('n_candidates', 'n_points', 'rejected_pct', 'reliability', 'shift_x_m', 'shift_y_m', 'shift_max_m')


def log(*a):
    print(*a, flush=True)


try:
    from osgeo import gdal as _gdal
    _gdal.UseExceptions()
except Exception:  # noqa: BLE001 - GDAL is checked by canobs_setup()
    pass


N_CORES, MAX_MEMORY_GB = 'auto', 'auto'          # set by align_series()


def n_cpus(n=None, images=()):
    """
    AROSICS processes: n (integer), or 'auto': processors minus a few, limited by the memory (each process holds
    the band used for the matching of the target and the reference: about 2 x their size + 0.3 GB); at most 60 on
    Windows (limit of its process pool).
    """
    from .resources import auto_workers
    n = N_CORES if n in (None, 'auto') else n
    per = 0.3
    try:
        from osgeo import gdal
        for p in images:
            ds = gdal.Open(p)
            per += 2 * ds.RasterXSize * ds.RasterYSize * gdal.GetDataTypeSize(ds.GetRasterBand(1).DataType) / 8 / 1e9
            ds = None
    except Exception:  # noqa: BLE001 - size unknown: default estimate
        per = 2.0
    k, why = auto_workers(per, n, MAX_MEMORY_GB, cap=60 if sys.platform == 'win32' else None)
    log(f'    AROSICS processes: {why}')
    return k


def date_of(name):
    """YYYYMMDD found in a file name, None if absent."""
    m = DATE_RE.search(os.path.basename(name))
    return ''.join(m.groups()) if m else None


def list_rasters(folder):
    """Dated rasters of a folder, sorted by date then name: list of (date, epoch, path)."""
    out = []
    for f in sorted(os.listdir(folder)):
        if f.lower().endswith(('.tif', '.tiff')) and date_of(f):
            out.append((date_of(f), os.path.splitext(f)[0], os.path.join(folder, f)))
    return sorted(out)


def _write_error(e, path):
    """A GDAL write error ('TIFFAppendToStrip: Write error', 'No space left') made readable: free space, causes."""
    msg = str(e)
    if not re.search(r'Write error|No space left|WriteEncoded|write failed|Permission denied', msg, re.I):
        return e
    from .resources import disk_free_gb
    d = os.path.dirname(path)
    free = disk_free_gb([d])[d]
    return RuntimeError(f'cannot write {path}: ' + (f'{free:.1f} GB free on its disk; ' if free is not None else '')
                        + 'full disk, no right to write there, or a file locked by another program (antivirus, '
                          'QGIS). GDAL: ' + msg.splitlines()[0])


def srs_of(path):
    """Coordinate system of a raster (osr.SpatialReference), None if it has none."""
    from osgeo import gdal, osr
    ds = gdal.Open(path)
    wkt = ds.GetProjection()
    ds = None
    if not wkt:
        return None
    srs = osr.SpatialReference()
    srs.ImportFromWkt(wkt)
    srs.SetAxisMappingStrategy(osr.OAMS_TRADITIONAL_GIS_ORDER)
    return srs


def srs_name(srs):
    """'EPSG:32622' (or the name of the system) for the messages."""
    if srs is None:
        return 'no coordinate system'
    code = srs.GetAuthorityCode(None)
    return f'{srs.GetAuthorityName(None)}:{code}' if code else (srs.GetName() or 'unknown system')


def same_srs(a, b):
    return a is not None and b is not None and bool(a.IsSame(b))


def nodata_of(band):
    """
    No-data value of a band, None if there is none. A NaN declared on an integer band (written by terra in the
    mosaics of canobsR before 1.0, NAflag = NA) means none: NaN cannot be a value of these pixels.
    """
    import math
    from osgeo import gdal
    v = band.GetNoDataValue()
    if v is not None and math.isnan(v) and band.DataType in (gdal.GDT_Byte, gdal.GDT_UInt16, gdal.GDT_Int16,
                                                           gdal.GDT_UInt32, gdal.GDT_Int32):
        return None
    return v


def grey_reference(src, dst, res=0.5, dst_srs=None):
    """
    Writes the reference version of a raster: aggregated (mean) to res metres, one band (mean of the 3 first bands
    of an RGB raster; band 1 of a single-band raster). RGB: white background (255) = no data. dst_srs (WKT): made in
    this coordinate system (reprojection of a reference in another system), default the one of src. Returns the
    area with data, in hectares.
    """
    import numpy as np
    from osgeo import gdal
    gdal.UseExceptions()
    ds = gdal.Open(src)
    nb = ds.RasterCount
    b1 = ds.GetRasterBand(1)
    tmp = dst + '.tmp.tif'
    if nb >= 3:
        nodata = nodata_of(b1)
        nodata = 255 if nodata is None else nodata
        gdal.Warp(tmp, ds, xRes=res, yRes=res, resampleAlg='average', srcNodata=nodata, dstNodata=nodata,
                  warpOptions=['UNIFIED_SRC_NODATA=YES'], creationOptions=GTIFF_OPTIONS, dstSRS=dst_srs,
                  srcAlpha=nb == 4 and ds.GetRasterBand(4).GetColorInterpretation() == gdal.GCI_AlphaBand)
        t = gdal.Open(tmp)
        arr = np.stack([t.GetRasterBand(i + 1).ReadAsArray().astype(np.float32) for i in range(3)])
        nd = t.GetRasterBand(1).GetNoDataValue()
        mask = np.any(arr == nd, axis=0) if nd is not None else np.zeros(arr.shape[1:], bool)
        grey = np.clip(np.round(arr.mean(axis=0)), 0, 254).astype(np.uint8)
        grey[mask] = 255
        out_nd, dtype = 255, gdal.GDT_Byte
    else:
        nodata = nodata_of(b1)
        gdal.Warp(tmp, ds, xRes=res, yRes=res, resampleAlg='average', srcNodata=nodata, dstSRS=dst_srs,
                  dstNodata=-9999 if nodata is None else nodata, creationOptions=GTIFF_OPTIONS,
                  outputType=gdal.GDT_Float32)
        t = gdal.Open(tmp)
        grey = t.GetRasterBand(1).ReadAsArray().astype(np.float32)
        out_nd = t.GetRasterBand(1).GetNoDataValue()
        mask = (grey == out_nd) | ~np.isfinite(grey)
        grey[mask] = out_nd
        dtype = gdal.GDT_Float32
    drv = gdal.GetDriverByName('GTiff')
    o = drv.Create(dst, t.RasterXSize, t.RasterYSize, 1, dtype, GTIFF_OPTIONS)
    o.SetGeoTransform(t.GetGeoTransform())
    o.SetProjection(t.GetProjection())
    o.GetRasterBand(1).WriteArray(grey)
    o.GetRasterBand(1).SetNoDataValue(out_nd)
    o = t = ds = None
    os.remove(tmp)
    return float((~mask).sum()) * res * res / 1e4


def _geotransform(path):
    from osgeo import gdal
    ds = gdal.Open(path)
    gt = ds.GetGeoTransform()
    ds = None
    return gt


def coregister(ref, target, out, grid_res=200, window_size=200, max_shift=60, max_iter=100, n_cores=None,
               min_points=10, resampling='cubic', points_csv=None, min_reliability=60, vector_map=None):
    """
    Aligns `target` (RGB mosaic) on `ref` (grey reference from grey_reference()) with AROSICS COREG_LOCAL, writes
    the aligned mosaic `out` (same resolution as the target) and returns (statistics, transformation). The
    transformation (tie points in map coordinates) can be applied to other mosaics with apply_transform().
    """
    import numpy as np
    from arosics import COREG_LOCAL
    from osgeo import gdal
    ds = gdal.Open(target)
    s_nd = nodata_of(ds.GetRasterBand(1))
    s_nd = 255 if s_nd is None else s_nd
    s_band = 2 if ds.RasterCount >= 3 else 1               # green band of RGB mosaics: closest to luminance
    ds = None
    r = gdal.Open(ref)
    r_nd = nodata_of(r.GetRasterBand(1))
    r = None
    tmp = out + '.tmp.tif'
    from .resources import with_fewer_processes

    def run(k):
        c = COREG_LOCAL(ref, target, grid_res=grid_res, window_size=(window_size, window_size), max_shift=max_shift,
                        max_iter=max_iter, CPUs=k, nodata=(r_nd, s_nd), r_b4match=1, s_b4match=s_band,
                        min_reliability=min_reliability,
                        path_out=tmp, fmt_out='GTIFF', out_crea_options=GTIFF_OPTIONS, resamp_alg_calc='cubic',
                        resamp_alg_deshift=resampling, align_grids=False, q=False, progress=False, ignore_errors=True)
        c.calculate_spatial_shifts()
        return c
    crl = with_fewer_processes(run, n_cpus(n_cores, (ref, target)), log=log)
    tab = crl.CoRegPoints_table
    ok = tab[(tab['OUTLIER'] == False) & (tab['ABS_SHIFT'] != crl.outFillVal)] if 'OUTLIER' in tab else tab  # noqa: E712
    n = int(len(ok))
    if points_csv:
        tab.to_csv(points_csv, index=False)
    if vector_map:                 # map of the shifts of the valid tie points over the mosaic (also when it fails)
        save_vector_map(crl, vector_map, f'{os.path.basename(target)}: {n} valid tie points of {len(tab)}\n'
                                         f'arrows: shift x 15; colour: shift (m); no arrow: no valid tie point')
    if n < min_points:
        raise RuntimeError(f'only {n} valid tie points of {len(tab)} candidates (minimum {min_points}): mosaic too '
                           f'different from the reference (clouds, other season, little overlap?)')
    crl.correct_shifts()
    os.replace(tmp, out)
    info = crl.coreg_info
    gt = _geotransform(target)
    gcps = [[gt[0] + g.GCPPixel * gt[1] + g.GCPLine * gt[2], gt[3] + g.GCPPixel * gt[4] + g.GCPLine * gt[5],
             g.GCPX, g.GCPY] for g in info['GCPList']]
    transform = {'gcps_map': gcps, 'reference projection': info['reference projection'],
                 'reference geotransform': list(info['reference geotransform']),
                 'reference grid': [list(map(float, x)) for x in info['reference grid']],
                 'mean_shifts_px': {k: float(v) for k, v in info['mean_shifts_px'].items()},
                 'mean_shifts_map': {k: float(v) for k, v in info['mean_shifts_map'].items()},
                 'nodata': s_nd}
    n_cand = int(len(tab))
    rel = None
    if 'RELIABILITY' in ok and n:
        r = ok['RELIABILITY'][ok['RELIABILITY'] != crl.outFillVal]
        rel = round(float(np.median(r)), 1) if len(r) else None
    stats = {'n_candidates': n_cand, 'n_points': n,
             'rejected_pct': round(100 * (1 - n / n_cand), 1) if n_cand else '',
             'reliability': '' if rel is None else rel,
             'shift_x_m': round(float(np.median(ok['X_SHIFT_M'])), 3),
             'shift_y_m': round(float(np.median(ok['Y_SHIFT_M'])), 3),
             'shift_max_m': round(float(np.max(np.abs(ok['ABS_SHIFT']))), 3)}
    return stats, transform


def _shift_copy(target, out, dx, dy):
    """Copy of target with its origin moved by (dx, dy) map units: a global shift, without resampling the pixels."""
    from osgeo import gdal
    tmp = out + '.tmp.tif'
    shutil.copy2(target, tmp)
    ds = gdal.Open(tmp, gdal.GA_Update)
    gt = list(ds.GetGeoTransform())
    gt[0] += dx
    gt[3] += dy
    ds.SetGeoTransform(gt)
    ds = None
    os.replace(tmp, out)


def save_vector_map(crl, path, title='', dpi=300, vector_scale=15):
    """
    JPEG map of the tie points of a local co-registration (AROSICS view_CoRegPoints): an arrow per valid tie point
    (direction and length of the shift, lengths multiplied by vector_scale) over the mosaic; the zones without arrow
    have no valid tie point (their shift is interpolated, or extrapolated, from the others). Never fails.
    """
    try:
        import matplotlib
        matplotlib.use('Agg')
        from matplotlib import pyplot as plt
        t0 = time.time()
        crl.view_CoRegPoints(shapes2plot='vectors', backgroundIm='tgt', vector_scale=vector_scale, title=title,
                             savefigPath=path, savefigDPI=dpi, showFig=False)
        plt.close('all')
        log(f'    map of the shifts: {path} ({time.time() - t0:.0f} s)')
    except Exception as e:  # noqa: BLE001 - the alignment is kept
        log(f'    (map of the shifts not made: {type(e).__name__}: {e})')


def coregister_global(ref, target, out, window_size=512, window_pos=None, max_shift=60, max_iter=100, n_cores=None,
                      min_reliability=50):
    """
    Global co-registration: one X/Y shift for the whole mosaic, measured by AROSICS COREG in one matching window
    (window_size pixels of the reference, at window_pos (x, y in map units) or at the centre of the overlap). The
    mosaic is not resampled: only its origin moves. Returns (statistics, transformation) like coregister().
    """
    from arosics import COREG
    from osgeo import gdal
    ds = gdal.Open(target)
    s_nd = nodata_of(ds.GetRasterBand(1))
    s_nd = 255 if s_nd is None else s_nd
    s_band = 2 if ds.RasterCount >= 3 else 1
    ds = None
    r = gdal.Open(ref)
    r_nd = nodata_of(r.GetRasterBand(1))
    r = None
    from .resources import with_fewer_processes

    def run(k):
        c = COREG(ref, target, ws=(window_size, window_size), wp=tuple(window_pos) if window_pos else (None, None),
                  max_shift=max_shift, max_iter=max_iter, CPUs=k, nodata=(r_nd, s_nd), r_b4match=1, s_b4match=s_band,
                  align_grids=False, q=True, ignore_errors=True)
        c.calculate_spatial_shifts()
        return c
    c = with_fewer_processes(run, n_cpus(n_cores, (ref, target)), log=log)
    if not c.success:
        raise RuntimeError('no shift found in the matching window (clouds, other season, little texture or overlap?): '
                           'try another window_pos or a larger window_size, or method = "local"')
    rel = float(c.shift_reliability) if c.shift_reliability is not None else None
    if rel is not None and rel < min_reliability:
        raise RuntimeError(f'shift found, but its reliability is {rel:.0f} % (minimum {min_reliability} %): try another '
                           f'window_pos or a larger window_size, or method = "local"')
    dx, dy = float(c.x_shift_map), float(c.y_shift_map)
    _shift_copy(target, out, dx, dy)
    transform = {'type': 'global', 'x_shift_map': dx, 'y_shift_map': dy}
    stats = {'n_candidates': '', 'n_points': '', 'rejected_pct': '', 'reliability': round(rel, 1) if rel is not None else '',
             'shift_x_m': round(dx, 3), 'shift_y_m': round(dy, 3), 'shift_max_m': round((dx ** 2 + dy ** 2) ** 0.5, 3)}
    return stats, transform


def apply_transform(transform, target, out, n_cores=None, resampling='cubic'):
    """
    Applies the transformation measured on another mosaic of the same Time-SIFT chunk (same geometry) to `target`
    (an orthomosaic, or an elevation model of the same date): global: the same shift of the origin; local: the tie
    points, in map coordinates, are converted to pixel coordinates of this raster, then AROSICS warps it.
    """
    if transform.get('type') == 'global':
        _shift_copy(target, out, transform['x_shift_map'], transform['y_shift_map'])
        return
    from arosics import DESHIFTER
    from osgeo import gdal
    ds = gdal.Open(target)
    nodata = nodata_of(ds.GetRasterBand(1))
    if nodata is None:
        nodata = transform.get('nodata', 255) if ds.RasterCount >= 3 else -9999
    ds = None
    gt = _geotransform(target)
    det = gt[1] * gt[5] - gt[2] * gt[4]
    gcps = []
    for xs, ys, xd, yd in transform['gcps_map']:
        dx, dy = xs - gt[0], ys - gt[3]
        px = (dx * gt[5] - dy * gt[2]) / det
        ln = (dy * gt[1] - dx * gt[4]) / det
        gcps.append(gdal.GCP(xd, yd, 0, px, ln))
    info = {'GCPList': gcps, 'reference projection': transform['reference projection'],
            'reference geotransform': transform['reference geotransform'],
            'reference grid': transform['reference grid'], 'mean_shifts_px': transform['mean_shifts_px'],
            'mean_shifts_map': transform['mean_shifts_map'], 'success': True}
    tmp = out + '.tmp.tif'
    from .resources import with_fewer_processes
    with_fewer_processes(lambda k: DESHIFTER(target, info, path_out=tmp, fmt_out='GTIFF', out_crea_options=GTIFF_OPTIONS,
                                             nodata=nodata, align_grids=False,
                                             resamp_alg=resampling, CPUs=k, q=True).correct_shifts(),
                         n_cpus(n_cores, (target,)), log=log)
    os.replace(tmp, out)


def _read_journal(path):
    if not os.path.isfile(path):
        return {}
    with open(path, newline='', encoding='utf-8') as f:
        return {r['epoch']: r for r in csv.DictReader(f)}


def _write_journal(path, rows):
    with open(path + '.tmp', 'w', newline='', encoding='utf-8') as f:
        w = csv.DictWriter(f, fieldnames=JOURNAL_FIELDS)
        w.writeheader()
        for r in sorted(rows.values(), key=lambda r: (r['date'], r['epoch'])):
            w.writerow({k: r.get(k, '') for k in JOURNAL_FIELDS})
    os.replace(path + '.tmp', path)


def _fmt(s):
    return f'{s / 60:.0f} min' if s < 5400 else f'{s / 3600:.1f} h'


def _chunks_of(mosaics, plan):
    """{epoch: chunk} from plan.csv of generate_mosaics() (a mosaic named <site_name><epoch>.tif)."""
    if not plan or not os.path.isfile(plan):
        return {}
    with open(plan, newline='', encoding='utf-8') as f:
        rows = list(csv.DictReader(f))
    ep_chunk = {r['epoch']: r['chunk'] for r in rows}
    out = {}
    for d, e, p in mosaics:
        hits = [x for x in ep_chunk if e == x or e.endswith(x)]
        if hits:
            out[e] = ep_chunk[max(hits, key=len)]
    return out


def align_series(mosaics_dir, out_dir, mode='fixed', reference=None, ref_resolution=0.5,
                 min_ref_coverage=0.9, grid_res=200, window_size=200, max_shift=60, max_iter=100, n_cores=None,
                 min_points=10, resampling='cubic', overwrite=False, on_error='continue', epochs=None,
                 plan=None, share_by_chunk=True, max_candidates=3, max_memory_gb='auto', method='local',
                 window_pos=None, min_reliability=None, dem_dir=None, provenance=None, out_file=None,
                 vector_map=True):
    """
    Aligns all the dated mosaics of mosaics_dir; results in out_dir (same file names), with align_journal.csv,
    the tie points (tie_points/), the transformations (transforms/) and the grey references (_references/).
    mosaics_dir can also be one mosaic (a .tif file, a date in its name not needed); out_file: the path of the
    aligned file (default out_dir/<same name>), out_dir is then its folder.

    Mosaics of the same Time-SIFT chunk (plan.csv of generate_mosaics) have the same geometry: with share_by_chunk,
    the transformation is measured once per chunk and reference, on its mosaic covering the largest area (or the
    next ones, up to max_candidates, if it fails), then applied to the other mosaics of the chunk.
    dem_dir: folder of the elevation models of the mosaics (same file names): each is moved with the transformation
    of its orthomosaic, in out_dir/dem. The inputs are never modified: out_dir must not be mosaics_dir (or inside it).
    Returns the journal (list of dicts).
    """
    global N_CORES, MAX_MEMORY_GB
    N_CORES, MAX_MEMORY_GB = n_cores or 'auto', max_memory_gb
    t_start = time.time()
    if min_reliability is None:              # AROSICS: 60 % for the tie points (local); canobsR: 50 % (global)
        min_reliability = 60 if method == 'local' else 50
    single = os.path.isfile(mosaics_dir)
    if out_file:
        out_dir = os.path.dirname(os.path.abspath(out_file))
    if single:
        out_one = out_file or os.path.join(out_dir, os.path.basename(mosaics_dir))
        if _same_path(out_one, mosaics_dir):
            raise ValueError(f'The aligned file would replace the mosaic {mosaics_dir}: give another name or folder.')
    else:
        _check_not_inside(out_dir, mosaics_dir)
    if dem_dir:
        _check_not_inside(os.path.join(out_dir, 'dem'), dem_dir)
    os.makedirs(out_dir, exist_ok=True)
    gdal_log = _quiet_gdal_warnings(out_dir)
    from . import provenance as prov
    versions_txt = prov.text(provenance, arosics=True)
    params = {'method': method, 'mode': mode, 'ref_resolution': ref_resolution, 'max_shift': max_shift,
              'max_iter': max_iter, 'resampling': resampling}
    params.update({'grid_res': grid_res, 'window_size': window_size, 'min_points': min_points,
                   'min_reliability': min_reliability} if method == 'local'
                  else {'window_size': window_size, 'window_pos': window_pos, 'min_reliability': min_reliability})

    def stamp(path, m, rec):
        """provenance of an aligned file in its metadata"""
        items = {'source': m[2], 'reference': rec.get('reference'), 'transform_from': rec.get('transform_from'),
                 'status': rec.get('status'), 'versions': versions_txt, 'parameters': params}
        items.update({k: rec.get(k) for k in QUALITY_FIELDS})
        prov.stamp(path, 'ALIGN', items, log, inherit_from=m[2])
    d_ref, d_pts, d_tr = (os.path.join(out_dir, x) for x in ('_references', 'tie_points', 'transforms'))
    for d in (d_ref, d_pts, d_tr):
        os.makedirs(d, exist_ok=True)
    f_journal = os.path.join(out_dir, 'align_journal.csv')
    jr = {} if overwrite else _read_journal(f_journal)
    if single:                                       # one mosaic: a date in its name is not needed
        name = os.path.basename(mosaics_dir)
        mosaics = [(date_of(name) or '', os.path.splitext(name)[0], os.path.abspath(mosaics_dir))]
    else:
        mosaics = list_rasters(mosaics_dir)
    if epochs and not single:
        mosaics = [m for m in mosaics if m[1] in set(epochs)]
    if not mosaics:
        raise ValueError(f'No mosaic with a date (YYYYMMDD) in its name in {mosaics_dir}')
    if method not in ('local', 'global'):
        raise ValueError("method must be 'local' or 'global'")
    if mode not in ('previous', 'fixed', 'nearest'):
        raise ValueError("mode must be 'previous', 'fixed' or 'nearest'")
    if mode in ('fixed', 'nearest') and not reference:
        raise ValueError(f"mode '{mode}' needs reference (a raster for 'fixed', a folder of dated rasters for 'nearest')")
    # coordinate system: one for all the mosaics; a reference in another one is reprojected (its grey version)
    srs_series = srs_of(mosaics[0][2])
    if srs_series is None:
        raise ValueError(f'{mosaics[0][2]} has no coordinate system')
    other = [m[1] for m in mosaics if not same_srs(srs_of(m[2]), srs_series)]
    if other:
        raise ValueError(f'The mosaics are not all in the same coordinate system ({srs_name(srs_series)} for '
                         f'{mosaics[0][1]}; other for: {", ".join(other[:5])}): align the mosaics of one system at a time')
    refs_to_check = [reference] if mode in ('fixed', 'previous') and reference else []
    if mode == 'nearest':
        refs_to_check = [r[2] for r in list_rasters(reference)]
    for r in refs_to_check:
        s_r = srs_of(r)
        if s_r is None:
            raise ValueError(f'The reference {r} has no coordinate system: define it (e.g. gdal_edit.py -a_srs) first')
        if not same_srs(s_r, srs_series):
            log(f'Reference {os.path.basename(r)} in {srs_name(s_r)}, mosaics in {srs_name(srs_series)}: its '
                f'{ref_resolution} m version is reprojected in {srs_name(srs_series)} (the reference itself is not modified)')
    log(f'Coordinate system of the mosaics: {srs_name(srs_series)}')
    out_of = lambda m: out_one if single else os.path.join(out_dir, os.path.basename(m[2]))   # noqa: E731
    by_epoch = {m[1]: m for m in mosaics}
    # disk: each aligned mosaic is about the size of its source (LZW), plus 10 % margin and the small references
    from .resources import disk_free_gb
    todo_bytes = sum(os.path.getsize(m[2]) for m in mosaics
                     if not (jr.get(m[1], {}).get('status') in ('done', 'anchor') and os.path.isfile(out_of(m))))
    need_gb, free_gb = todo_bytes * 1.1 / 1e9 + 1, disk_free_gb([out_dir])[out_dir]
    if free_gb is not None and free_gb < need_gb:
        raise RuntimeError(f'not enough free space on the disk of {out_dir}: {free_gb:.1f} GB free, about '
                           f'{need_gb:.0f} GB needed for the aligned mosaics. Free some space, or give an out_dir on '
                           f'another disk.')
    finished = lambda e: (jr.get(e, {}).get('status') in ('done', 'anchor')   # noqa: E731
                          and os.path.isfile(jr[e].get('file', ''))
                          and (e not in by_epoch or _same_path(jr[e]['file'], out_of(by_epoch[e])))
                          and (jr[e].get('method') or 'local') == method)      # other method: aligned again

    def grey(path, tag):
        """grey ref_resolution version of a raster (cached); returns (path, hectares)."""
        # '_v2': grey versions made since the no-data value NaN of the mosaics is ignored (before, the white
        # background of these mosaics could be taken for data): the older ones are not used
        g = os.path.join(d_ref, f'{tag}_{ref_resolution}m_v2.tif')
        if (not os.path.isfile(g) or os.path.getmtime(g) < os.path.getmtime(path)
                or not same_srs(srs_of(g), srs_series)):
            try:
                ha = grey_reference(path, g, ref_resolution,
                                    None if same_srs(srs_of(path), srs_series) else srs_series.ExportToWkt())
            except RuntimeError as e:
                raise _write_error(e, g) from e
        else:
            from osgeo import gdal
            ds = gdal.Open(g)
            a = ds.GetRasterBand(1).ReadAsArray()
            nd = nodata_of(ds.GetRasterBand(1))
            ha = float((a != nd).sum()) * ref_resolution ** 2 / 1e4
        return g, ha

    refs = []
    if mode == 'nearest':
        refs = list_rasters(reference)
        if not refs:
            raise ValueError(f'No raster with a date (YYYYMMDD) in its name in {reference}')
        log(f'{len(refs)} dated references in {reference} ({refs[0][0]} to {refs[-1][0]})')

    def ref_of(m):
        """reference raster of a mosaic in modes fixed and nearest."""
        if mode == 'fixed':
            return reference
        return min(refs, key=lambda r: (abs(_days(r[0], m[0])), _days(r[0], m[0]) < 0))[2]   # tie: the one before

    # units: mosaics sharing one transformation (same chunk and same reference), or single mosaics
    chunk = _chunks_of(mosaics, plan) if share_by_chunk else {}
    if chunk:
        log(f'Plan {plan}: {len(set(chunk.values()))} chunks. The transformation is measured once per chunk'
            + (' and reference' if mode != 'previous' else '') + ', then applied to the other mosaics of the chunk.')
    units = {}
    for m in mosaics:
        key = (chunk.get(m[1], 'mosaic_' + m[1]), ref_of(m) if mode != 'previous' else '')
        units.setdefault(key, []).append(m)

    # coverage (choice of the mosaic measured in each unit; mode previous: references covering enough of the site)
    cover = {}
    if mode == 'previous' or any(len(u) > 1 for u in units.values()):
        log(f'Coverage of the {len(mosaics)} mosaics ({ref_resolution} m versions for the matching, cached in {d_ref}: '
            f'grey for RGB rasters, band 1 for single-band rasters such as a lidar model)...')
        for d, e, p in mosaics:
            cover[e] = grey(p, 'mosaic_' + e)[1]
    cmax = max(cover.values()) if cover else 0
    if mode == 'previous':
        log(f'  largest mosaic: {cmax:.1f} ha; a reference must cover at least {min_ref_coverage * cmax:.1f} ha')
    for u in units.values():                       # candidates to measure: largest coverage first, then date
        u.sort(key=lambda m: (-cover.get(m[1], 0), m[0], m[1]))
    order = sorted(units, key=lambda k: (units[k][0][0], units[k][0][1]))   # by date of the measured mosaic

    n_todo = sum(not finished(m[1]) for m in mosaics)
    log(f'{len(mosaics) - n_todo}/{len(mosaics)} mosaics already aligned; {n_todo} to align ({method}, mode {mode}, '
        f'{len(units)} transformation(s))')
    k, durations = 0, []
    unit_tr = {}                                    # epoch -> file of the transformation of its unit
    measured = {}                                   # unit -> (epoch measured, aligned file) for mode previous

    for key in order:
        u = units[key]
        f_tr = os.path.join(d_tr, re.sub(r'[^A-Za-z0-9_.-]', '_', '_'.join(x for x in key if x) or key[0])
                            + ('_global' if method == 'global' else '') + '.json')
        for m in u:
            unit_tr[m[1]] = f_tr
        done_rep = next((m for m in u if finished(m[1]) and jr[m[1]].get('transform_from') == m[1]), None)
        if done_rep:
            measured[key] = (done_rep[1], out_of(done_rep), jr[done_rep[1]]['status'])
        if all(finished(m[1]) for m in u):
            continue
        t0 = time.time()
        transform, rec_rep, ref_name = None, None, ''
        # 1. transformation of the unit: already measured, identity (anchor) or measured now
        if done_rep and (jr[done_rep[1]]['status'] == 'anchor' or os.path.isfile(f_tr)):
            if jr[done_rep[1]]['status'] != 'anchor':
                import json
                with open(f_tr, encoding='utf-8') as f:
                    transform = json.load(f)
            ref_name = jr[done_rep[1]].get('reference', '')
        else:
            if mode == 'previous':
                prev = [measured[o] for o in order[:order.index(key)] if o in measured]
                good = [x for x in prev if cover.get(x[0], 0) >= min_ref_coverage * cmax]
                if prev and not good:
                    log(f'WARNING: no aligned mosaic before covers {min_ref_coverage:.0%} of the site: the last one is used')
                ref_path = (good or prev)[-1][1] if prev else reference
                ref_name = ((good or prev)[-1][0] + ' (aligned)') if prev else (os.path.basename(reference) if reference else '')
            else:
                ref_path = key[1]
                ref_name = os.path.basename(ref_path)
            if mode == 'previous' and not ref_path:
                rep = u[0]
                for m in u:                              # anchor of the series: the whole unit is kept as it is
                    shutil.copy2(m[2], out_of(m))
                    jr[m[1]] = {'epoch': m[1], 'date': m[0], 'chunk': chunk.get(m[1], ''), 'file': out_of(m),
                                'reference': '', 'transform_from': rep[1], 'method': method, 'status': 'anchor',
                                'coverage_ha': cover.get(m[1], ''), 'seconds': 0,
                                'message': 'anchor of the series, not moved', 'versions': versions_txt}
                    stamp(out_of(m), m, jr[m[1]])
                k += len(u)
                log(f'[{k}/{n_todo}] {rep[1]}' + (f' and the {len(u) - 1} other mosaics of {key[0]}' if len(u) > 1 else '')
                    + ': anchor of the series (copied as they are)')
                measured[key] = (rep[1], out_of(rep), 'anchor')
                _write_journal(f_journal, jr)
                continue
            if ref_path.startswith(out_dir):
                tag = 'aligned_' + os.path.splitext(os.path.basename(ref_path))[0]
            else:
                tag = 'ref_' + re.sub(r'[^A-Za-z0-9_-]', '_', os.path.splitext(os.path.basename(ref_path))[0])
            g, _ = grey(ref_path, tag)
            errors = []
            for m in u[:max(1, max_candidates)]:
                k_m = k + 1
                log(f'[{k_m}/{n_todo}] {m[1]} -> reference {ref_name}'
                    + (f' (transformation of {key[0]}: {len(u)} mosaics)' if len(u) > 1 else '') + ' ...')
                tm = time.time()
                try:
                    if method == 'global':
                        stats, transform = coregister_global(g, m[2], out_of(m), window_size=window_size,
                                                             window_pos=window_pos, max_shift=max_shift,
                                                             max_iter=max_iter, n_cores=n_cores,
                                                             min_reliability=min_reliability)
                    else:
                        stats, transform = coregister(g, m[2], out_of(m), grid_res=grid_res, window_size=window_size,
                                                      max_shift=max_shift, max_iter=max_iter, n_cores=n_cores,
                                                      min_points=min_points, resampling=resampling,
                                                      points_csv=os.path.join(d_pts, m[1] + '.csv'),
                                                      min_reliability=min_reliability,
                                                      vector_map=os.path.join(d_pts, m[1] + '_vector_map.jpeg')
                                                      if vector_map else None)
                except KeyboardInterrupt:
                    raise
                except Exception as ex:  # noqa: BLE001 - next candidate, then recorded in the journal
                    errors.append(f'{m[1]}: {type(ex).__name__}: {ex}'.replace('\n', ' '))
                    log(f'    failed: {errors[-1]}' + ('; next mosaic of the chunk' if len(u) > len(errors) else ''))
                    if os.path.isfile(out_of(m) + '.tmp.tif'):
                        os.remove(out_of(m) + '.tmp.tif')
                    continue
                import json
                with open(f_tr, 'w', encoding='utf-8') as f:
                    json.dump(transform, f)
                rec_rep = {'epoch': m[1], 'date': m[0], 'chunk': chunk.get(m[1], ''), 'file': out_of(m),
                           'reference': ref_name, 'transform_from': m[1], 'method': method, 'status': 'done',
                           'coverage_ha': cover.get(m[1], ''), 'seconds': round(time.time() - tm), 'message': '',
                           'versions': versions_txt}
                rec_rep.update(stats)
                stamp(out_of(m), m, rec_rep)
                jr[m[1]] = rec_rep
                k += 1
                measured[key] = (m[1], out_of(m), 'done')
                what = (f'global shift (reliability {stats["reliability"]} %)' if method == 'global'
                        else f'{stats["n_points"]} tie points, median shift')
                log(f'[{k}/{n_todo}] {m[1]}: {what} ({stats["shift_x_m"]}, {stats["shift_y_m"]}) m, '
                    f'{time.time() - tm:.0f} s')
                _write_journal(f_journal, jr)
                break
            if transform is None:
                for m in u:
                    if not finished(m[1]):
                        k += 1
                        jr[m[1]] = {'epoch': m[1], 'date': m[0], 'chunk': chunk.get(m[1], ''), 'file': out_of(m),
                                    'reference': ref_name, 'transform_from': '', 'method': method, 'status': 'failed',
                                    'coverage_ha': cover.get(m[1], ''), 'seconds': round(time.time() - t0),
                                    'message': ' | '.join(errors), 'versions': versions_txt}
                log(f'FAILED: no transformation for {key[0]} ({len(u)} mosaic(s)): ' + ' | '.join(errors))
                _write_journal(f_journal, jr)
                if on_error == 'stop':
                    raise RuntimeError(' | '.join(errors))
                continue
            done_rep = next(m for m in u if jr.get(m[1], {}).get('transform_from') == m[1])
        # 2. the other mosaics of the unit: same transformation
        for m in u:
            if finished(m[1]):
                continue
            tm = time.time()
            rec = {'epoch': m[1], 'date': m[0], 'chunk': chunk.get(m[1], ''), 'file': out_of(m), 'reference': ref_name,
                   'transform_from': done_rep[1], 'method': method, 'coverage_ha': cover.get(m[1], ''),
                   'versions': versions_txt}
            try:
                if transform is None:                  # anchor unit
                    shutil.copy2(m[2], out_of(m))
                    rec.update(status='anchor', message='same chunk as the anchor, not moved')
                else:
                    apply_transform(transform, m[2], out_of(m), n_cores=n_cores, resampling=resampling)
                    rec.update(status='done', message=f'transformation of {done_rep[1]} (same chunk)')
                stamp(out_of(m), m, rec)
            except KeyboardInterrupt:
                raise
            except Exception as ex:  # noqa: BLE001 - recorded in the journal
                rec.update(status='failed', message=f'{type(ex).__name__}: {ex}'.replace('\n', ' '))
                if on_error == 'stop':
                    jr[m[1]] = rec
                    _write_journal(f_journal, jr)
                    raise
            rec['seconds'] = round(time.time() - tm)
            jr[m[1]] = rec
            k += 1
            log(f'[{k}/{n_todo}] {m[1]}: {rec["status"]}, {rec["message"]} ({rec["seconds"]} s)')
            _write_journal(f_journal, jr)
        durations.append((time.time() - t0) / len(u))
        left = (n_todo - k) * sum(durations) / len(durations)
        log(f'    remaining about {_fmt(left)}')

    if dem_dir:
        _align_dems(mosaics, jr, dem_dir, out_dir, unit_tr, n_cores, versions_txt, params)
        _write_journal(f_journal, jr)

    rows = [{f: jr[m[1]].get(f, '') for f in JOURNAL_FIELDS} for m in mosaics if m[1] in jr]
    failed = [r for r in rows if r['status'] == 'failed']
    _summarise_gdal_warnings(gdal_log)
    log(f'Alignment: {len(rows) - len(failed)}/{len(mosaics)} mosaics aligned'
        + (f', {len(failed)} failed: ' + ', '.join(r['epoch'] for r in failed) if failed else '')
        + f' ({_fmt(time.time() - t_start)} for this run). Journal: {f_journal}')
    return rows


def _quiet_gdal_warnings(out_dir):
    """
    The warnings of GDAL (printed by AROSICS and its processes, e.g. hundreds of 'Value 255 in the source dataset
    has been changed to 254 ...') go to out_dir/logs/gdal_warnings.log instead of the console; the errors still
    stop the step. CPL_LOG is read by GDAL at its first message, in this process and in the processes of AROSICS,
    which inherit the environment. Returns the path of the file.
    """
    d = os.path.join(out_dir, 'logs')
    os.makedirs(d, exist_ok=True)
    f = os.path.join(d, 'gdal_warnings.log')
    open(f, 'w').close()                         # the warnings of this run only
    for k, v in (('CPL_LOG', f), ('CPL_LOG_APPEND', 'YES')):
        os.environ[k] = v
        try:
            from osgeo import gdal
            gdal.SetConfigOption(k, v)
        except Exception:  # noqa: BLE001 - only the console is less quiet
            pass
    return f


def _summarise_gdal_warnings(path):
    """One line instead of the GDAL warnings of this run (written in `path`)."""
    try:
        with open(path, encoding='utf-8', errors='replace') as fh:
            lines = [x for x in fh if x.strip()]
    except OSError:
        return
    if not lines:
        return
    n254 = sum('changed to 254' in x for x in lines)
    msg = f'GDAL: {len(lines)} warning(s) in {path}'
    if n254:
        msg += (f' ({n254} "Value 255 ... changed to 254": white pixels (255) of the mosaic set to 254, so that 255 '
                f'stays the no-data background; no effect on the alignment)')
    log(msg)

def _same_path(a, b):
    return os.path.normcase(os.path.realpath(a)) == os.path.normcase(os.path.realpath(b))


def _check_not_inside(out, src):
    """The inputs are never overwritten: out must not be src, nor a folder inside it."""
    o, i = os.path.normcase(os.path.realpath(out)), os.path.normcase(os.path.realpath(src))
    if o == i or o.startswith(i.rstrip(os.sep) + os.sep):
        raise ValueError(f'The output folder {out} is the folder of the inputs ({src}) or inside it: the outputs would '
                         f'replace the inputs. Give another output folder.')


def _align_dems(mosaics, jr, dem_dir, out_dir, unit_tr, n_cores, versions_txt, params):
    """
    Elevation model of each aligned mosaic (same file name in dem_dir) moved with the transformation of its
    orthomosaic (same date, same geometry), in out_dir/dem; resampled bilinearly (local method). Column 'dem' of the
    journal: done, no elevation model, failed: <error>. Redone when the orthomosaic was aligned again.
    """
    import json
    from . import provenance as prov
    d_out = os.path.join(out_dir, 'dem')
    os.makedirs(d_out, exist_ok=True)
    todo = [m for m in mosaics if jr.get(m[1], {}).get('status') in ('done', 'anchor')]
    log(f'Elevation models ({dem_dir}): moved like their orthomosaic -> {d_out}')
    n_done = 0
    for m in todo:
        rec = jr[m[1]]
        src = os.path.join(dem_dir, os.path.basename(m[2]))
        out = os.path.join(d_out, os.path.basename(rec.get('file') or m[2]))     # name of the aligned mosaic
        if not os.path.isfile(src):
            rec['dem'] = 'no elevation model'
            continue
        if (rec.get('dem') == 'done' and os.path.isfile(out) and os.path.isfile(rec.get('file', ''))
                and os.path.getmtime(out) >= os.path.getmtime(rec['file'])):
            continue
        tm = time.time()
        try:
            if rec['status'] == 'anchor':
                shutil.copy2(src, out)
            else:
                with open(unit_tr[m[1]], encoding='utf-8') as f:
                    transform = json.load(f)
                apply_transform(transform, src, out, n_cores=n_cores, resampling='bilinear')
            rec['dem'] = 'done'
            prov.stamp(out, 'ALIGN', {'source': src, 'transform_from': rec.get('transform_from'),
                                      'reference': rec.get('reference'), 'status': rec['status'],
                                      'versions': versions_txt, 'parameters': params,
                                      'note': 'elevation model moved with the transformation of its orthomosaic'},
                       log, inherit_from=src)
            n_done += 1
            log(f'    {m[1]}: elevation model {"copied (anchor)" if rec["status"] == "anchor" else "moved"} '
                f'({time.time() - tm:.0f} s)')
        except KeyboardInterrupt:
            raise
        except Exception as ex:  # noqa: BLE001 - recorded in the journal, next one
            rec['dem'] = f'failed: {type(ex).__name__}: {ex}'.replace('\n', ' ')
            log(f'    {m[1]}: elevation model FAILED: {rec["dem"]}')
            if os.path.isfile(out + '.tmp.tif'):
                os.remove(out + '.tmp.tif')
    n_no = sum(jr[m[1]].get('dem') == 'no elevation model' for m in todo)
    log(f'Elevation models: {n_done} moved in this run' + (f', {n_no} mosaic(s) without elevation model' if n_no else ''))


def _days(a, b):
    """b - a in days (dates YYYYMMDD)."""
    import datetime
    da = datetime.date(int(a[:4]), int(a[4:6]), int(a[6:8]))
    db = datetime.date(int(b[:4]), int(b[4:6]), int(b[6:8]))
    return (db - da).days
