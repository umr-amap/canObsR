# This script is based on the following work :
# Fabrice Vinatier, & Denis Feurer. (2023). Time-SIFT module for Agisoft Metashape software. Zenodo. https://doi.org/10.5281/zenodo.8359982

import sys
import os
from os import path
import re
import numpy as np
import Metashape as scan
import time
import argparse
import shutil

try:
    from .flights import epoch_of_folder
except ImportError:                                  # run as a script
    from flights import epoch_of_folder

#scan.License().activate('your_license_key')

def str2bool(v):
    """
    Converts string to bool. Ex : str2bool('True') = True
    """
    if v is None or isinstance(v, bool):
        return v
    if v.lower()=='none':
        return None
    elif v.lower() in ('yes', 'true', 't', 'y', '1'):
        return True
    elif v.lower() in ('no', 'false', 'f', 'n', '0'):
        return False
    else:
        raise argparse.ArgumentTypeError('Boolean value expected.')


EPOCH_OF = {}      # chunk label (flight folder) -> epoch decided by the plan (column epoch of plan_mosaics())


def add_all_chunks(doc, pathDIR=None, folder_names=None, epochs_of=None):
    """
    Loads all RGB photos into the project, one chunk per subfolder in pathDIR. folder_names: names of sub-folders
    of pathDIR, or full paths of flight folders; epochs_of: {folder (as in folder_names): epoch} decided by the plan.
    """
    print(pathDIR)
    #os.chdir(pathDIR)
    if folder_names is not None:
        epochs = [d for d in folder_names]
    else:
        epochs = [d for d in os.listdir(pathDIR) if os.path.isdir(os.path.join(pathDIR, d))]
    print("epochs : ", epochs)

    # We remove all existing chunks and add them one by one
    for chk in doc.chunks:
        doc.remove(chk)
    EPOCH_OF.clear()
    used = set()
    for ep in epochs:
        ep_path = os.path.join(pathDIR, ep)                 # ep: a name in pathDIR, or a full path
        ep_name = base = os.path.basename(os.path.normpath(ep))
        k = 1
        while ep_name in used:                              # same folder name in two places (full paths)
            k += 1
            ep_name = f'{base}_{k}'
        used.add(ep_name)
        if epochs_of and epochs_of.get(ep):
            EPOCH_OF[ep_name] = epochs_of[ep]
        elif ep_name != base:
            EPOCH_OF[ep_name] = epoch_of_folder(base) or base
        add_TimeSIFT_chunk(doc, ep_path = ep_path, epoch_name = ep_name)


def _cam_epoch(label):
    """Epoch of a camera labelled '<flight folder>_EPOCH_<image>' (date, plus the drone if any)."""
    folder = label.split("_EPOCH_")[0]
    return EPOCH_OF.get(folder) or epoch_of_folder(folder) or folder


def add_TimeSIFT_chunk(doc, ep_path="", epoch_name=""):
    """
    Adds a single RGB chunk to the project
    """
    if len([chk for chk in doc.chunks if chk.label == epoch_name])==0:
        doc.addChunk()
        chunk=doc.chunks[len(doc.chunks)-1]
        chunk.label=epoch_name
        [f for f in os.listdir(ep_path) if os.path.isfile(os.path.join(ep_path, f))]
        dirName=ep_path
        listOfFiles = list()
        for (dirpath, dirnames, filenames) in os.walk(dirName):
            listOfFiles += [os.path.join(dirpath, file) for file in filenames if file.lower().endswith(('.png', '.jpeg', '.jpg', '.tif', '.tiff'))]     

        chunk.addPhotos(listOfFiles)
        for cam in chunk.cameras:
            cam.label = (str(chunk.label) + "_EPOCH_" + cam.label)


def merge_chunk_TimeSIFT(doc):
    """
    Merges all chunks into a single one
    """
    start_time = time.time()
    for chk_sel in doc.chunks:
        chunk_non_aligned = [chk.key for chk in doc.chunks if re.search("TimeSIFT", chk.label) is not None]
        chunk_non_aligned.append(chk_sel.key)
        doc.mergeChunks(chunks=chunk_non_aligned)
        TS_chunk = [chk for chk in doc.chunks if re.search("TimeSIFT", chk.label) is not None]
        doc.remove(TS_chunk)
        merged_chunk = doc.chunks[-1]
        merged_chunk.label = "TimeSIFT"
        doc.remove(chk_sel)
        for cam in [i for i in merged_chunk.cameras if re.search(chk_sel.label,i.label) is not None]:
            cam.transform = None
    print("Time spent merging photos : ", time.time() - start_time)


def align_TimeSIFT_chunk(doc, downscale_factor = 1, keypoint_limit = 100000, tiepoint_limit = 10000):
    """
    Aligns all cameras in the merged chunk. The photos that are not aligned are matched again with twice the limits.
    """
    start_time = time.time()
    keypoint_limit, tiepoint_limit = int(keypoint_limit), int(tiepoint_limit)
    TS_chunk=[chk for chk in doc.chunks if re.search("TimeSIFT",chk.label) is not None][0]
    TS_chunk.matchPhotos(downscale=downscale_factor, generic_preselection=True, reference_preselection=True,
                         reference_preselection_mode=scan.ReferencePreselectionSource, keypoint_limit=keypoint_limit,
                         tiepoint_limit=tiepoint_limit,keep_keypoints=False)
    # loop to re-align non-aligned photos
    nb_aligned_before = 0
    nb_aligned_after = 100
    while nb_aligned_after != nb_aligned_before:
        nb_aligned_before = len([i for i in TS_chunk.cameras if i.transform])
        TS_chunk.matchPhotos(downscale=downscale_factor, generic_preselection=True, reference_preselection=True,
                             reference_preselection_mode=scan.ReferencePreselectionSource, keypoint_limit=2*keypoint_limit,
                             tiepoint_limit=2*tiepoint_limit,keep_keypoints=False)
        TS_chunk.alignCameras()
        nb_aligned_after = len([i for i in TS_chunk.cameras if i.transform])
    aligned_cameras = [i for i in TS_chunk.cameras if i.transform]
    print("------",str(len(aligned_cameras)),"cameras aligned out of",len(TS_chunk.cameras),"----")
    TS_chunk.resetRegion()
    TS_chunk.optimizeCameras()
    TS_chunk.updateTransform()
    print("Temps spent aligning photos : ", time.time() - start_time)


def report_color_calibration(chunk, label=""):
    """
    Prints what calibrateColors() estimated for the sensors of a chunk (vignetting), to document the processing.
    Only reads attributes: never fails.
    """
    try:
        for s in chunk.sensors:
            v = getattr(s, "vignetting", None)
            print(f"Colour calibration {label}: sensor '{s.label}': vignetting = {v!r}")
            if v:
                items = v if isinstance(v, (list, tuple)) else [v]
                attrs = [a for a in dir(items[0]) if not a.startswith("_")]
                print(f"    attributes: {attrs}")
                for k, item in enumerate(items):
                    vals = {a: getattr(item, a) for a in attrs if not callable(getattr(item, a, None))}
                    print(f"    band {k}: {vals}")
        cam = next((c for c in chunk.cameras if c.transform), None)
        if cam is not None:
            attrs = [a for a in dir(cam) if not a.startswith("_") and re.search("col|vign|calib", a, re.I)]
            print(f"Colour calibration {label}: camera attributes {attrs}")
    except Exception as e:
        print(f"Colour calibration {label}: report not available ({e})")


def split_TimeSIFT_chunk(doc, group_by_flight = False):
    """
    After the alignement, splits the merged chunk into smaller chunks, each representing a date (default) or a flight

    Parameters:
    group_by_flight (bool): 
        If True, regroups data by flight. Else, regroup it by date (default)
    """
    TS_chunk = [chk for chk in doc.chunks if (re.search("TimeSIFT", chk.label) is not None)][0]
    if group_by_flight:
        TS_chunk_names=np.unique([cam.label.split("_EPOCH_")[0] for cam in TS_chunk.cameras])
    else:
        # epoch of each camera from the name of its flight folder: date, plus the drone if the folder names one
        # ("RGB_20250115_Matrice4E" -> "20250115_Matrice4E"), so that two drones flown the same day give two mosaics
        TS_chunk_names=np.unique([_cam_epoch(cam.label) for cam in TS_chunk.cameras])
    print(TS_chunk_names)
    for chk_name in TS_chunk_names:
        if len([chk for chk in doc.chunks if chk.label == chk_name])==0:
            NewChunk = TS_chunk.copy()
            NewChunk.label=chk_name
            if group_by_flight:
                t = [cam.label.split("_EPOCH_")[0] == chk_name for cam in NewChunk.cameras]
            else:
                t = [_cam_epoch(cam.label) == chk_name for cam in NewChunk.cameras]
            list_cameras = [NewChunk.cameras[i] for i, x in enumerate(t) if not x]
            NewChunk.remove(list_cameras)
    

def process_splited_TimeSIFT_chunks_one_by_one(doc, out_dir_ortho = None, out_dir_DEM = None, site_name="", resol_ref = 0, crs = None, from_mesh=False, downscale_factor_depth_map = 2, suffix = ""):
    """
    Generate depth map, dense cloud, DEM and orthomosaic for one image. Always saves orthomosaic and saves DEM if specified. Can also create orthomosaic based on the mesh model, 
    in which case the DEM will not be generated.

    Parameters:
    out_dir_ortho (str): 
        Folder where the orthomosaics are saved 
    out_dir_DEM (str, optional): 
        Folder where the DEMs are saved. If no path is specified, the DEMs are not saved by default
    site_name (str, optional): 
        Adds the data site name into the names of all created folders and files, to better separate generated data from different projects. If not specified, the names will stay generic
    """
    TS_chunks = [chk for chk in doc.chunks if (re.search("TimeSIFT", chk.label) is None)]
    TS_chunks = [chk for chk in TS_chunks if chk.enabled]

    # Projection of the products. The DEM and the orthomosaic are built directly in it, so that they are not
    # resampled at the export (the chunk itself is in the coordinate system of the photos, WGS84).
    proj = scan.OrthoProjection()
    proj.type=scan.OrthoProjection.Type.Planar
    proj.crs=scan.CoordinateSystem(crs)

    for chk in TS_chunks:
        start_time = time.time()
        NewChunk=chk
        NewChunk.buildDepthMaps(downscale=downscale_factor_depth_map, filter_mode=scan.AggressiveFiltering)
        t_depth_maps = time.time()
        print(f"Time to build depth map : {t_depth_maps - start_time} seconds")
        NewChunk.buildPointCloud(point_colors=True)
        t_dense_cloud = time.time()
        print(f"Time to build dense cloud : {t_dense_cloud - t_depth_maps} seconds")
        if from_mesh:
            NewChunk.buildUV(mapping_mode=scan.AdaptiveOrthophotoMapping)
            NewChunk.buildModel(source_data=scan.PointCloudData)
            NewChunk.buildOrthomosaic(surface_data=scan.ModelData, resolution=resol_ref, projection=proj)
        else:
            NewChunk.buildDem(source_data=scan.PointCloudData, resolution=resol_ref, projection=proj)
            t_DEM = time.time()
            print(f"Time to build DEM : {t_DEM - t_dense_cloud} seconds")
            NewChunk.buildOrthomosaic(surface_data=scan.ElevationData, resolution=resol_ref, projection=proj)
            t_ortho = time.time()
            print(f"Time to build ortho : {t_ortho - t_DEM} seconds")
        t_end = time.time()
        print(f"Total process time for the image : {t_end - start_time} seconds")
        img_compress=scan.ImageCompression(tiff_compression = scan.ImageCompression.TiffCompressionLZW, tiff_big = True)
        img_compress.tiff_big = True            #apparently necessary, maybe because of ImageCompression init that doesn't deal with bigTiff ?
        doc.save(os.path.join(out_dir_ortho, '_temp_.psx'))

        try :
            NewChunk.exportRaster(os.path.join(out_dir_ortho, f"{site_name}{str(NewChunk.label)}{suffix}.tif"),source_data=scan.OrthomosaicData, image_format=scan.ImageFormatTIFF,
                                projection=proj, resolution=resol_ref,clip_to_boundary=True,save_alpha=False, split_in_blocks = False, image_compression = img_compress)
            
        # if the raster file is too big and bigTiff doesn't work for some reason, it will be divided into 10000*10000 blocks
        except:
            os.remove(os.path.join(out_dir_ortho, f"{site_name}{str(NewChunk.label)}{suffix}.tif"))
            NewChunk.exportRaster(os.path.join(out_dir_ortho, f"{site_name}{str(NewChunk.label)}{suffix}.tif"),source_data=scan.OrthomosaicData, image_format=scan.ImageFormatTIFF,
                                    projection=proj, resolution=resol_ref,clip_to_boundary=True,save_alpha=False, split_in_blocks = True, block_width=10000, block_height=10000, image_compression=img_compress)

        if out_dir_DEM is not None and from_mesh:
            print("from_mesh: no DEM is built, nothing exported in out_dir_DEM")
        elif out_dir_DEM is not None:
            NewChunk.exportRaster(os.path.join(out_dir_DEM, f"{site_name}{str(NewChunk.label)}{suffix}.tif"),source_data=scan.ElevationData, image_format=scan.ImageFormatTIFF, image_compression = img_compress,
                                projection=proj, resolution=resol_ref,clip_to_boundary=True, save_alpha=False)


#TODO : confirm whether or not DEMs and project are to be saved by default
def Time_SIFT_process(pathDIR,
                      out_dir_ortho, 
                      out_dir_DEM=None,      
                      out_dir_project=None,   
                      data_type="RGB",
                      resol_ref=0, 
                      crs="EPSG::4326", 
                      site_name = "",
                      calibrate_col = True,
                      calibrate_col_by = "chunk",
                      sun_sensor = False,
                      group_by_flight = False,
                      from_mesh = False,
                      downscale_factor_alignement = 1,
                      downscale_factor_depth_map = 2,
                      suffix = "",
                      folder_names = None,
                      epochs_of = None,
                      keypoint_limit = 100000,
                      tiepoint_limit = 10000,
                      ):
    """
    Executes the complete Time_SIFT process : Loads all photos from the input folder and its subdirectories into a Metashape project . These photos will then be merged, aligned,
    before the orthomosaic and (optionally) DEMs will be generated for each date (or for each flight)

    :param str pathDIR: Path to the folder where the data is located. Inside this folder, there should be one subfolder per flight, with the date of the flight specified in the folder name in the YYYYMMDD format.
    :param str out_dir_ortho: Folder where the orthomosaics are saved.
    :param str out_dir_DEM: Folder where the DEMs are saved. If no path is specified, the DEMs are not saved by default.
    :param str out_dir_project: Folder where the Metashape project is saved. If no path is specified, the project is not saved by default.
    :param str data_type: The type of the data used. Either 'RGB' (default) or 'MS' (for multispectral images).
    :param float resol_ref: The resolution (in meters) used to generate DEMs and orthomosaics. By default, metashape will compute it.
    :param str crs: Coordinate system used, in a string format. Example: crs="EPSG::4326" (default value).
    :param str site_name: Adds the data site name into the names of all created folders and files, to better separate generated data from different projects. If not specified, the names will stay generic.
    :param bool calibrate_col: Whether or not to apply white balance. Defaults to True.
    :param str calibrate_col_by: "chunk" (default): colour calibration of all the images of all the dates together, on
        the merged Time-SIFT chunk, before the split (colours harmonised inside and between mosaics); "date": colour
        calibration of each date alone, on each chunk after the split (colours harmonised inside each mosaic only).
    :param bool sun_sensor: Whether or not to calibrate the reflectance using the sun sensor. Only applies to multispectral images. Defaults to False.
    :param bool group_by_flight: If True, regroups data by flight. Else, regroup it by date (default).
    :param bool from_mesh: Generates the orthomosaics based on the mesh model rather than the DEM. In this case, the DEM will not be created.
    :param int downscale_factor_alignement: Alignment accuracy (0 - Highest, 1 - High, 2 - Medium, 4 - Low, 8 - Lowest). Defaults to 1.
    :param int downscale_factor_depth_map: Depth map quality (1 - Ultra high, 2 - High, 4 - Medium, 8 - Low, 16 - Lowest). Defaults to 2.
    :param int keypoint_limit: keypoints per photo for the alignment (doubled for the photos matched again). Defaults to 100000.
    :param int tiepoint_limit: tie points per photo for the alignment (doubled for the photos matched again). Defaults to 10000.

    :return: None
    """
    doc = scan.Document()
    assert data_type in ["RGB", "MS"]
    #for file naming purposes
    if site_name != "":
       site_name = site_name + "_"

    out_dir_ortho = os.path.abspath(out_dir_ortho)

    calibrate_col = str2bool(calibrate_col)
    if calibrate_col_by not in ("chunk", "date"):
        raise ValueError('calibrate_col_by must be "chunk" or "date"')
    sun_sensor = str2bool(sun_sensor)
    group_by_flight = str2bool(group_by_flight)
    from_mesh = str2bool(from_mesh)

    os.makedirs(out_dir_ortho, exist_ok=True)
    
    if out_dir_DEM is not None:  
        if out_dir_DEM == "" :
           out_dir_DEM = os.path.join(os.path.dirname(out_dir_ortho), "DEM")
        else:
            out_dir_DEM = os.path.abspath(out_dir_DEM)
            os.makedirs(out_dir_DEM, exist_ok=True)
    #TODO : store all times into log file, or add progress bars
    start_time = time.time()
    if data_type == "RGB" or data_type == "MS":
        add_all_chunks(doc, pathDIR = os.path.abspath(pathDIR), folder_names = folder_names, epochs_of = epochs_of)
        merge_chunk_TimeSIFT(doc)
        t_add_data = time.time()
        print(f"Time spent loading and merging photos : {t_add_data - start_time} seconds")

    """
    elif data_type == "MS" :
        add_all_MS_photos(doc, pathDIR = pathDIR)
        t_add_data = time.time()
        print("Time spent loading and merging photos : ", t_add_data - start_time)
    """
    
    if sun_sensor and data_type=='MS':
        TS_chunk = [chk for chk in doc.chunks if (re.search("TimeSIFT", chk.label) is not None)][0]
        TS_chunk.calibrateReflectance(use_sun_sensor=True)

    align_TimeSIFT_chunk(doc, downscale_factor = downscale_factor_alignement,
                         keypoint_limit = keypoint_limit, tiepoint_limit = tiepoint_limit)
    t_align = time.time()
    print(f"Time spent for the alignement : {t_align - t_add_data} seconds")
    
    # The project needs to be saved before building DEMs and orthomosaics
    doc.save(os.path.join(out_dir_ortho, '_temp_.psx'))

    # Color calibration of all the dates together (before the split)
    if calibrate_col and calibrate_col_by == "chunk" and (data_type=='RGB' or data_type=='MS'):
        TS_chunk = [chk for chk in doc.chunks if (re.search("TimeSIFT", chk.label) is not None)][0]
        print("Colour calibration: all the dates together")
        TS_chunk.calibrateColors(scan.TiePointsData, white_balance=True)
        report_color_calibration(TS_chunk, "(all the dates)")

    doc.save(os.path.join(out_dir_ortho, '_temp_.psx'))
    
    split_TimeSIFT_chunk(doc, group_by_flight = group_by_flight)
    t_split = time.time()

    # Color calibration of each date alone (after the split: each chunk only contains the cameras of its date)
    if calibrate_col and calibrate_col_by == "date" and (data_type=='RGB' or data_type=='MS'):
        for chk in [c for c in doc.chunks if re.search("TimeSIFT", c.label) is None and c.enabled]:
            print("Colour calibration of the date", chk.label)
            chk.calibrateColors(scan.TiePointsData, white_balance=True)
            report_color_calibration(chk, f"({chk.label})")
        doc.save(os.path.join(out_dir_ortho, '_temp_.psx'))

    process_splited_TimeSIFT_chunks_one_by_one(doc, 
                                               out_dir_ortho = out_dir_ortho, 
                                               out_dir_DEM = out_dir_DEM, 
                                               site_name = site_name,
                                               resol_ref = resol_ref, 
                                               crs = crs, 
                                               from_mesh = from_mesh,
                                               downscale_factor_depth_map = downscale_factor_depth_map, 
                                               suffix = suffix)
    print(f"Time spent for the final process for all images : {time.time() - t_split} seconds")
    print(f"Time spent for the complete pipeline : {time.time() - start_time} seconds")
    doc.save(os.path.join(out_dir_ortho, '_temp_.psx'))
    
    if out_dir_project is not None :
        if out_dir_project == "" :
            out_dir_project = out_dir_ortho
        else:
            out_dir_project = os.path.abspath(out_dir_project)
            os.makedirs(out_dir_project, exist_ok=True)
        doc.save(os.path.join(out_dir_project, f"Metashape_Project_{site_name}.psx"))
    
    doc.clear()
    os.remove(os.path.join(out_dir_ortho, '_temp_.psx'))
    try:
        shutil.rmtree(os.path.join(out_dir_ortho, '_temp_.files'))
    except Exception as e:
        print(f"{e}\nThere was an error trying to delete the temp project at {os.path.join(out_dir_ortho, '_temp_.files')}. Please delete it manually")
    

if __name__ == '__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('--crs', type=str, default="EPSG::4326")
    parser.add_argument('--pathDIR', type=str)
    parser.add_argument('--out_dir_ortho', type=str)
    parser.add_argument('--out_dir_dem', type=str, default = None,)
    parser.add_argument('--out_dir_project', type=str, default = None)
    parser.add_argument('--resol_ref', type=float, default = 0)
    parser.add_argument('--data_type', type=str, default = 'RGB')
    parser.add_argument('--site_name', type=str, default = "")
    parser.add_argument('--calibrate_col', default = True)
    parser.add_argument('--calibrate_col_by', default = "chunk", choices = ["chunk", "date"])
    parser.add_argument('--sun_sensor', default = False)
    parser.add_argument('--group_by_flight', default = False)
    parser.add_argument('--from_mesh', default = False)
    parser.add_argument('--folder_names', default = None)
    parser.add_argument('--downscale_factor_alignement', type=int, default = 1)
    parser.add_argument('--downscale_factor_depth_map', type=int, default = 2)
    parser.add_argument('--suffix', type=str, default = "")
    parser.add_argument('--keypoint_limit', type=int, default = 100000)
    parser.add_argument('--tiepoint_limit', type=int, default = 10000)
    args = parser.parse_args()

    if len(sys.argv) > 1:
        print("args : ", args)
        Time_SIFT_process(pathDIR = args.pathDIR, 
                        out_dir_ortho = args.out_dir_ortho, 
                        out_dir_DEM = args.out_dir_dem, 
                        out_dir_project = args.out_dir_project,
                        data_type = args.data_type, 
                        resol_ref = args.resol_ref, 
                        crs = args.crs,
                        site_name = args.site_name,
                        calibrate_col = args.calibrate_col,
                        calibrate_col_by = args.calibrate_col_by,
                        sun_sensor = args.sun_sensor,
                        group_by_flight = args.group_by_flight,
                        from_mesh = args.from_mesh,
                        downscale_factor_alignement = args.downscale_factor_alignement,
                        downscale_factor_depth_map = args.downscale_factor_depth_map,
                        suffix = args.suffix,
                        folder_names = args.folder_names,
                        keypoint_limit = args.keypoint_limit,
                        tiepoint_limit = args.tiepoint_limit,
                        )