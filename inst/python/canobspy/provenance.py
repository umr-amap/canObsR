"""
Provenance of the files made by canobsR: versions (canobsR, photogrammetry engine, AROSICS, GDAL) and settings,
written in the journals and in the metadata of the GeoTIFF files (terra::describe(file) in R, gdalinfo, QGIS:
Properties > Information).

Each step writes its own keys, so that an aligned and aggregated mosaic keeps the trace of the steps before it when
they are copied: CANOBS_MOSAIC_* (generate_mosaics), CANOBS_ALIGN_* (align_mosaics), CANOBS_AGGREGATE_*
(aggregate_mosaics).
"""
import datetime
import json


def versions(arosics=False):
    """{'GDAL': ..., 'AROSICS': ...} of this Python environment."""
    out = {}
    try:
        from osgeo import gdal
        out['GDAL'] = gdal.__version__
    except Exception:  # noqa: BLE001 - reported as unknown
        out['GDAL'] = '?'
    if arosics:
        try:
            import arosics as a
            out['AROSICS'] = a.__version__
        except Exception:  # noqa: BLE001
            out['AROSICS'] = '?'
    return out


def text(provenance=None, arosics=False, **more):
    """'canobsR 1.0.0, commit abc1234 (...); AROSICS 1.14.0; GDAL 3.10.1' for the journals."""
    p = dict(provenance or {})
    parts = [f"canobsR {p.pop('canobsR')}"] if p.get('canobsR') else []
    parts += [f'{k} {v}' for k, v in p.items() if v]
    parts += [f'{k} {v}' for k, v in more.items() if v]
    parts += [f'{k} {v}' for k, v in versions(arosics).items()]
    return '; '.join(parts)


def stamp(path, prefix, items, log=None, inherit_from=None):
    """
    Adds metadata items to a GeoTIFF: CANOBS_<prefix>_<KEY> = value (dicts and lists in JSON), plus the date.
    inherit_from: the file it was made from, whose CANOBS_* items (of the steps before) are copied first. Never
    fails: a file that cannot be updated is reported in the log.
    """
    try:
        from osgeo import gdal
        md = {}
        if inherit_from:
            src = gdal.Open(inherit_from)
            md.update({k: v for k, v in (src.GetMetadata() or {}).items()
                       if k.startswith('CANOBS_') and not k.startswith(f'CANOBS_{prefix}_')})
            src = None
        md[f'CANOBS_{prefix}_DATE'] = datetime.datetime.now().isoformat(timespec='seconds')
        for k, v in items.items():
            if v is None or v == '':
                continue
            md[f'CANOBS_{prefix}_{k.upper()}'] = json.dumps(v) if isinstance(v, (dict, list, tuple)) else str(v)
        ds = gdal.Open(path, gdal.GA_Update)
        old = ds.GetMetadata() or {}
        old.update(md)
        ds.SetMetadata(old)
        ds = None
    except Exception as e:  # noqa: BLE001 - the file is made, only its metadata is missing
        if log:
            log(f'    (provenance not written in the metadata of {path}: {type(e).__name__}: {e})')


def clean_nodata(path, log=None):
    """
    Removes a NaN no-data value declared on the integer bands of a GeoTIFF (terra writes it with NAflag = NA):
    NaN cannot be a value of these pixels, and some programs (AROSICS) refuse it. Returns True if changed.
    """
    import math
    try:
        from osgeo import gdal
        ds = gdal.Open(path, gdal.GA_Update)
        changed = False
        for i in range(1, ds.RasterCount + 1):
            b = ds.GetRasterBand(i)
            v = b.GetNoDataValue()
            if v is not None and math.isnan(v) and b.DataType in (gdal.GDT_Byte, gdal.GDT_UInt16, gdal.GDT_Int16,
                                                               gdal.GDT_UInt32, gdal.GDT_Int32):
                b.DeleteNoDataValue()
                changed = True
        ds = None
        return changed
    except Exception as e:  # noqa: BLE001 - reported only
        if log:
            log(f'    (no-data value of {path} not cleaned: {type(e).__name__}: {e})')
        return False


def stamp_many(entries, prefix, clean=True):
    """
    stamp() for a list of {'file': path, 'items': {...}}; files that do not exist are skipped. clean: also removes
    a NaN no-data value of integer bands (clean_nodata). Returns the count.
    """
    import os
    n = 0
    for e in entries:
        if os.path.isfile(e['file']):
            if clean:
                clean_nodata(e['file'], print)
            stamp(e['file'], prefix, e.get('items') or {}, print)
            n += 1
    return n
