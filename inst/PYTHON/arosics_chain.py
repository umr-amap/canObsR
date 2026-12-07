
import rasterio 
import numpy as np
import argparse
import sys
import os
from arosics import COREG, COREG_LOCAL, DESHIFTER
from rasterio.windows import Window
import pandas as pd
import warnings
from osgeo import gdal
import pickle
from shapely.geometry import Polygon
import shutil
import warnings

def parse_tuple(arg):
    try:
        # Evaluate the string to convert it to a tuple
        return tuple(map(int, arg.strip("()").split(",")))
    except ValueError:
        raise argparse.ArgumentTypeError(f"Invalid tuple format: '{arg}'. Expected format: '(int,int)'")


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
    elif v in [0, 1]:
        return bool(v)
    else:
        raise argparse.ArgumentTypeError('Boolean value expected.')

def compress_LZW(file_path):
    with rasterio.open(file_path) as src:
        
        meta = src.meta.copy()
        if src.profile.get('compress', 'Uncompressed')!='lzw':
            print(f"Image {file_path} is being compressed")
            # Update the metadata to use LZW compression
            meta.update(compress='lzw', bigtiff=True)
            im = src.read()
            src.close()
            # Write the data to a new file with LZW compression
            with rasterio.open(file_path, 'w', **meta) as dst:
                dst.write(im)

        else:
            print(f"No compression needed for image : {file_path}")


def harmonize_crs(input_path, ref_path, compress_lzw=False):
    """
    Forces two raster files to have the same coordinate system : takes the crs of the reference file and writes it into the input file. Also optionnally performx a LZW compression on the image(s)

    Parameters:
    input file (str): 
        Path to the first image
    ref_path (str): 
        Path to the second image (reference)
    compress_lzw (bool, optional):  
        If True (default), performs a lzw compression on the image(s)
    """
    tmp_dir = os.path.join(os.path.dirname(input_path), "_temp")
    out_input = input_path
    with rasterio.open(ref_path) as ds_ref:
        metadata_ref = ds_ref.meta.copy()
        crs_ref = metadata_ref['crs']
        
        with rasterio.open(input_path) as ds_in:
            metadata_in = ds_in.meta.copy()
            correction_needed = metadata_in['crs']!=metadata_ref['crs']
            print("harmonization needed : ", correction_needed)
            if correction_needed:
                img_in = ds_in.read()
                metadata_in['crs'] = crs_ref
            
                if compress_lzw:
                    if ds_in.profile.get('compress', 'Uncompressed')!='lzw':
                        metadata_in.update(compress='lzw', bigtiff=True)
                        print(f"Input image {input_path} will be compressed")
                    else:
                        print(f"No compression needed for input image : {input_path}")

                ds_in.close() 

        ds_ref.close()
    if correction_needed :
        if not os.path.exists(tmp_dir):
            os.mkdir(tmp_dir)
        elif os.path.exists(tmp_dir) and len(os.listdir(tmp_dir)) != 0:
            raise ValueError(f"Attempting to create a temp folder in {os.path.dirname(input_path)} but a non-empty folder named '_temp' already exists. Please empty it or rename it")
        with rasterio.open(os.path.join(tmp_dir, os.path.basename(input_path)), "w", **metadata_in) as ds_out:
            ds_out.write(img_in)
            ds_out.close()
        out_input = os.path.join(tmp_dir, os.path.basename(input_path))
    return out_input, correction_needed


def to_GCPList(points_table, fill_val=-9999):
    """
    Creates a list of GCP in the proper format from the csv of coregistration results.
    """

    try:
        GDF = points_table.loc[points_table.ABS_SHIFT != fill_val, :].copy()
    except AttributeError:
        # self.CoRegPoints_table has no attribute 'ABS_SHIFT' because all points have been excluded
        return []

    if getattr(GDF, 'empty'):  # GDF.empty returns AttributeError
        return []
    else:
        # exclude all points flagged as outliers
        if 'OUTLIER' in GDF.columns:
            outliers = []
            for a in GDF.OUTLIER:
                try:
                    a=int(a)
                except:
                    if a == 'True':
                        a = True
                    elif a == 'False':
                        a = False
                outliers.append(a)
    
            GDF.OUTLIER = outliers

            GDF = GDF[GDF.OUTLIER.__eq__(False)].copy()

        avail_TP = len(GDF)
        if not avail_TP:
            # no point passed all validity checks
            return []

        if avail_TP > 7000:
            GDF = GDF.sample(7000)
            warnings.warn('By far not more than 7000 tie points can be used for warping within a limited '
                            'computation time (due to a GDAL bottleneck). Thus these 7000 points are randomly chosen '
                            'out of the %s available tie points.' % avail_TP)

        # calculate GCPs
        GDF['X_MAP_new'] = GDF.X_MAP + GDF.X_SHIFT_M
        GDF['Y_MAP_new'] = GDF.Y_MAP + GDF.Y_SHIFT_M
        GDF['GCP'] = GDF.apply(lambda GDF_row: gdal.GCP(GDF_row.X_MAP_new,
                                                        GDF_row.Y_MAP_new,
                                                        0,
                                                        GDF_row.X_IM,
                                                        GDF_row.Y_IM),
                                axis=1)
        GCPList = GDF.GCP.tolist()

        return GCPList
    


def apply_saved_matrix(im_path, out_dir_path, metadata_path, suffix=""):
    """
    Applies a saved arosics transformation to a file or a group of files located inside a folder

    Parameters:
        :param str im_path: Path to the target image, or to a folder containing multiple target images. Images must be of Geotiff format.
        :param str out_dir_path: Directory where the outputs will be saved.
        :param str metadata_path: path to the .pkl file where the metadata of the specified tranformation have been saved.
        
    Returns:
        Nothing
    """
    extensions = ('.tif', '.tiff', '.TIF', '.TIFF')
    if os.path.isfile(im_path):
        files = [im_path] if im_path.endswith(extensions) else []
    
    elif os.path.isdir(im_path):
        files = [file for file in sorted(os.listdir(im_path)) if file.endswith(extensions)]

    if len(files)==0:
        raise ValueError(f"The files must be of GeoTiff format")
    
    print("files : ", files)
    with open(metadata_path, 'rb') as meta:
        dict_metadata = pickle.load(meta)
        coreg_info = dict_metadata["cor_info"]
        
        if dict_metadata['type']=="local":
            coreg_info['GCPList'] = to_GCPList(dict_metadata['csv'], -9999)

        for file in files:
        
            current_file_path = os.path.join(im_path, file)
            path_out = os.path.join(out_dir_path, file.split('.')[0].replace("_temp", "") + f"{suffix}.tif")               #
            CR = DESHIFTER(current_file_path, coreg_info, path_out=path_out, fmt_out="GTIFF")
            CR.correct_shifts() 
    meta.close()



def call_arosics(path_in, path_ref, path_out=None, corr_type = 'global', max_shift=250, max_iter=5, window_size=256, window_pos = (None, None), mp=None, min_reliability = 60, grid_res=None, save_data = True, save_vector_plot = False):
    """
    Calls arosics functions to perform a global or local co-registration between two images. Option to save the coregistrated image, and in the case of a local CoReg, the tie points data and the vector shift map.

    Parameters:
        path_in (str): 
            source path of the target image, i.e. the image to be shifted
        path_ref (str): 
            Path to the refernce image 
        path_out (str, optional): 
            target path of the coregistered image. Defaults to None, in which case nothing will be written to disk
        corr_type (str): 
            Type of co-registration. Either 'global' (default) or 'local'
        max_shift (int): 
            maximum shift distance in reference image pixel units
        max_iter (int): 
            maximum number of iterations for matching (default: 5)
        window_size (int): 
            custom matching window size [pixels] as (X, Y) tuple (default: (256,256))
        window_pos (tuple(int)): 
            custom matching window position as (X, Y) map coordinate in the same projection as the reference image (default: central position of image overlap). Only used when performing global co-registration
        min_reliability (int):
            minimum reliability threshold (in %), below which tie points are marked as false-positives. Only applies to local co-registration
        grid_res (int): 
            tie point grid resolution in pixels of the target image (x-direction). Only applies to local co-registration. By default, generates a 25*25 points grid.
        mp (int): 
            Number of CPUs to use. If None (default), all available CPUs are used. If mp=1, no multiprocessing is done. 
        save_data (bool): 
            If True (default), saves the transformation metadata in a .pkl file, and the tie points data in a csv file. The latter only happens when performing local co-registration
        save_vector_plot (bool): 
            If True (default), saves the a map of the calculated tie point grid in a JPEG file. Has an effect only when performing local co-registration

    Returns:
        A COREG object containing all info on the calculated shifts
    """
    #CPUs = None if mp else 1
    CPUs = mp if mp is None else int(mp)
    print(f"CPUs : {CPUs if CPUs is not None else 'all'}")

    print("Input image : ", os.path.basename(path_in))
    print("Reference image : ", os.path.basename(path_ref))

    if corr_type=='global':
        CR = COREG(path_ref, path_in, path_out=path_out, fmt_out="GTIFF", ws=(window_size, window_size), wp=window_pos, max_shift=max_shift, max_iter=max_iter, CPUs=CPUs)
        CR.correct_shifts()
        if save_data :
            # shifts = CR.coreg_info['corrected_shifts_map']
            # shift_x, shift_y = shifts['x'], shifts['y']
            # df = pd.DataFrame({'Shift_X':[shift_x], 'Shift_Y':[shift_y]})
            # df.to_csv(os.path.join(os.path.dirname(path_out), os.path.basename(path_out).split('.')[0] + '_shift.csv'), index=False)
            dict_metadata = dict({'type':"global", "cor_info":CR.coreg_info})
            with open(os.path.join(os.path.dirname(path_out), os.path.basename(path_out).split('.')[0] + '_metadata.pkl'), 'wb') as file:
                pickle.dump(dict_metadata, file)

    elif corr_type=='local':
        if grid_res is None:
            rast = rasterio.open(path_in)
            meta = rast.meta.copy()
            grid_res = int(np.max((meta['height']//25, meta['width']//25)))
            print(grid_res)
            rast.close()
        CR = COREG_LOCAL(path_ref, path_in, path_out=path_out, fmt_out="GTIFF", window_size=(window_size, window_size), max_shift=max_shift, max_iter=max_iter, CPUs=CPUs, grid_res=grid_res, min_reliability = min_reliability)
        CR.correct_shifts()
        if save_data:
            df = CR.CoRegPoints_table
            df.to_csv(os.path.join(os.path.dirname(path_out), os.path.basename(path_out).split('.')[0] + '_CoRegPoints_table.csv'), index=False)
            cor_info = CR.coreg_info
            del(cor_info['GCPList'])
            dict_metadata = dict({'type':"local", 'csv':df, 'cor_info':cor_info})
            with open(os.path.join(os.path.dirname(path_out), os.path.basename(path_out).split('.')[0] + '_metadata.pkl'), 'wb') as file:
                pickle.dump(dict_metadata, file)        #cor_info
        if save_vector_plot:
            DPI=300
            vector_scale=15
            CR.view_CoRegPoints(shapes2plot = 'vectors', savefigPath = path_out.split('.')[0] + f"_vector_map_{DPI}DPI.JPEG", savefigDPI=DPI, vector_scale=vector_scale, backgroundIm='tgt')
        #compress_LZW(path_out)
    return CR.coreg_info

def complete_arosics_process(path_in, 
                             ref_filepath, 
                             out_dir_path, 
                             corr_type = 'global', 
                             max_shift=250,
                             max_iter=5, 
                             min_reliability=60,
                             grid_res=None, 
                             window_size=None, 
                             window_pos = (None, None), 
                             mp=None, 
                             compress_lzw=False, 
                             save_data = True, 
                             save_vector_plot = False, 
                             apply_matrix=False, 
                             suffix = "",
                             ):
    """
    Complete pipeline that uses arosics to perform a global or local co-registration on a file or a group of files located inside a folder. In the case of a local CoReg, option to save the tie points data and the vector shift map.

    :param str path_in: Path to the target image, or to a folder containing multiple target images. Images must be of Geotiff format.
    :param str ref_filepath: Path to the reference image.
    :param str out_dir_path: Directory where the outputs will be saved.
    :param str corr_type: Type of co-registration. Either 'global' (default) or 'local'.
    :param int max_shift: Maximum shift distance in reference image pixel units.
    :param int max_iter: Maximum number of iterations for matching (default: 5).
    :param int min_reliability: Minimum reliability threshold (in %), below which tie points are marked as false-positives. Only applies to local co-registration
    :param int grid_res: Tie point grid resolution in pixels of the target image (x-direction). Only applies to local co-registration.
    :param int window_size: Custom matching window size [pixels] as (X, Y) tuple.
    :param tuple window_pos: Custom matching window position as (X, Y) map coordinate in the same projection as the reference image (default: central position of image overlap). Only used when performing global co-registration.
    :param int mp: Number of CPUs to use. If None (default), all available CPUs are used. If mp=1, no multiprocessing is done.
    :param bool compress_lzw:  If True (default), perform a lzw compression on the image(s)
    :param bool save_data: If True (default), saves the transformation metadata in a .pkl file, and the tie points data in a csv file. The latter only happens when performing local co-registration
    :param bool save_vector_plot: If True, saves the a map of the calculated tie point grid in a JPEG file. Has an effect only when performing local co-registration.
    :param bool apply_matrix: When correcting multiple images, whether or not to directly apply the shifts computed for the first image to all the remaining ones, instead of computing the shifts for each one independently. Defaults to False.
        Using this option allows faster computing time and better alignment between input images.
        The time saved will decrease if the images have different bounds, as additionnal work is necessary to ensure a correct alignement. (Currently, temporary padded images are created in that case, we hope to change that soon)
                        
    :returns: A COREG info object (if path_in is a file or if apply_matrix is True) or a list of COREG info objects (if path_in is a folder and apply_matrix is False) containing all info on the calculated shift(s).
    """

    assert corr_type in ['global', 'local']
    rm_temp_files = False
    apply_matrix = str2bool(apply_matrix)
    save_vector_plot = str2bool(save_vector_plot)
    save_data = str2bool(save_data)
    compress_lzw = str2bool(compress_lzw)
    mp = mp if mp is None else int(mp)
    grid_res = grid_res if grid_res is None else int(grid_res)
    window_size = window_size if window_size is None else int(window_size)
    max_iter = int(max_iter)
    max_shift = int(max_shift)
    #Set default values for window_size
    if corr_type == 'global':
        if window_size is None :
            window_size = 512
        grid_res = ""
    elif corr_type == 'local':
        if window_size is None :
            window_size = 256 

    if not os.path.exists(out_dir_path):
        os.mkdir(out_dir_path)

    extensions = ('.tif', '.tiff', '.TIF', '.TIFF')

    path_in = os.path.abspath(path_in)
    ref_filepath = os.path.abspath(ref_filepath)
    out_dir_path = os.path.abspath(out_dir_path)
    try :
        if os.path.isfile(path_in):
            tmp_path = os.path.join(os.path.dirname(path_in), "_temp/")
            if not path_in.endswith(extensions):
                raise ValueError(f"The specified file '{path_in}' must be of GeoTiff format")
            else:
                path_in, corr = harmonize_crs(path_in, ref_filepath, compress_lzw=compress_lzw)
                if corr:
                    rm_temp_files = True
                path_out = os.path.join(out_dir_path, path_in.split('/')[-1].split('\\')[-1].split('.')[0] + f"{suffix}.tif")           #f'_aligned_{corr_type}.tif'
                warnings_list = []
                with warnings.catch_warnings(record=True) as w:
                    warnings.simplefilter("always")
                    try:
                        CR_info = call_arosics(path_in,
                                            ref_filepath,
                                            path_out=path_out, 
                                            corr_type=corr_type, 
                                            mp=mp, 
                                            window_size=window_size, 
                                            window_pos=window_pos, 
                                            max_shift=max_shift, 
                                            max_iter=max_iter, 
                                            min_reliability=min_reliability, 
                                            grid_res=grid_res, 
                                            save_vector_plot=save_vector_plot, 
                                            save_data=save_data)
                    except Exception as e:
                        print(f"\n\nAn error occurred trying to align the image {os.path.basename(path_in)} : {str(e)}")
                    for warning in w:
                        warnings_list.append(str(warning.message))
                    if not warnings_list:
                        print(f"\n\nThe image {os.path.basename(path_in)} finished processing, but with warning(s) : ")
                        for warn in warnings_list:
                            print(warn)

                
        elif os.path.isdir(path_in):
            tmp_path = os.path.join(path_in, "_temp/")
            files = [file for file in sorted(os.listdir(path_in)) if file.endswith(extensions)]
            print("files : ", files)

            if len(files)==0:
                raise ValueError(f"The specified directory '{path_in}' does not contain any GeoTiff files.")

            elif not apply_matrix :
                list_CR_info = []
                errors = []
                warnings_list = []
                for i in range(len(files)):
                    file = files[i]
                    current_file_path = os.path.join(path_in, file)
                    current_file_path, corr = harmonize_crs(current_file_path, ref_filepath, compress_lzw=compress_lzw)
                    if corr:
                        rm_temp_files = True
                    path_out = os.path.join(out_dir_path, file.split('.')[0].replace("_temp", "") + f"{suffix}.tif")
                    with warnings.catch_warnings(record=True) as w:
                        warnings.simplefilter("always")
                        CR_info = None
                        try:
                            CR_info = call_arosics(current_file_path, 
                                                    ref_filepath, 
                                                    path_out=path_out, 
                                                    corr_type=corr_type, 
                                                    mp=mp, 
                                                    window_size=window_size, 
                                                    window_pos=window_pos, 
                                                    max_shift=max_shift, 
                                                    max_iter=max_iter, 
                                                    min_reliability=min_reliability,
                                                    grid_res=grid_res, 
                                                    save_vector_plot=save_vector_plot, 
                                                    save_data=save_data)
                        except Exception as e:
                            errors.append((os.path.basename(current_file_path), str(e)))
                        for warning in w:
                            warnings_list.append((os.path.basename(current_file_path), str(warning.message)))
                    list_CR_info.append(CR_info)

                if errors:
                    print(f"\n\nThe following {len(errors)} files caused an error : ")
                    for file, err in errors:
                        print(f"\n - {file} : {err}")
                if warnings_list:
                    print(f"\n\nThe following {len(warnings_list)} files finished processing, but with a warning : ")
                    for file, warn in warnings_list:
                        print(f"\n - {file} : {warn}")
                elif not errors and not warnings_list:
                    print("All objects processed successfully!")
                return list_CR_info
            
            else:
                hlist, blist, glist, dlist, band_count = [], [], [], [], []
                for file in files:
                    meta = rasterio.open(os.path.join(path_in, file)).meta.copy()
                    tf = list(meta['transform'])
                    hlist.append(tf[5])
                    blist.append(tf[5] + tf[4]*meta['height'])
                    glist.append(tf[2])
                    dlist.append(tf[2] + tf[0]*meta['width'])
                    band_count.append(meta['count'])
                
                """
                If the images don't all have the same extent, add padding so they do
                """
                if not (all(x == hlist[0] for x in hlist) and all(x == glist[0] for x in glist)):
                    mask_coords = [np.min(glist), np.min(blist), np.max(dlist), np.max(hlist)]
                    geom = Polygon([(mask_coords[0], mask_coords[1]), (mask_coords[0], mask_coords[3]), (mask_coords[2], mask_coords[3]), (mask_coords[2], mask_coords[1])])
                    num_cols = int(np.ceil((mask_coords[2]-mask_coords[0]) / tf[0]))
                    num_rows = int(np.ceil((mask_coords[1]-mask_coords[3]) / tf[4]))
                    #print("mask dimensions : ", (num_cols, num_rows))
                    #print("Mask : ", geom.bounds)
                    # All images are padded to fit the geometry of the mask
                    if not os.path.exists(os.path.join(path_in, "_temp")):
                        os.mkdir(os.path.join(path_in, "_temp"))
                    elif os.path.exists(os.path.join(path_in, "_temp")) and len(os.path.join(path_in, "_temp")) != 0:
                        raise ValueError(f"Attempting to create a temp folder in {path_in} but a non-empty folder named '_temp' already exists. Please empty it or rename it")
                    for i in range(len(files)) :
                        file = files[i]
                        rast = rasterio.open(os.path.join(path_in, file))
                        img = rast.read()
                        #print("image shape : ", img.shape)

                        padded_data = np.ones((band_count[i], num_rows, num_cols), dtype=img.dtype)*255
                        
                        # Calculate the offset to pad the smaller raster
                        row_offset = int((geom.bounds[3] - rast.bounds.top) / abs(rast.res[0]))
                        col_offset = int((rast.bounds.left - geom.bounds[0]) / abs(rast.res[1]))
                        
                        # Define the window to copy the smaller raster into the padded data array
                        window = Window(col_offset, row_offset, img.shape[2], img.shape[1])

                        # Copy the smaller raster into the padded data array
                        padded_data[:, window.row_off : window.row_off+window.height, window.col_off : window.col_off+window.width] = img
                        # Update the metadata for the padded raster
                        target_tf = rasterio.Affine(list(rast.meta.copy()['transform'])[0], 0.0, mask_coords[0], 0.0, list(rast.meta.copy()['transform'])[4], mask_coords[3])
                        profile = rast.profile
                        profile.update(width=padded_data.shape[2], height=padded_data.shape[1], transform=target_tf,
                                        bounds=geom.bounds, count = band_count[i])
                        #print("padded img shape : ", padded_data.shape)
                        out_path = os.path.join(tmp_path, f"{file.split('.')[0]}.tif")
                        #files[i] = f"{file.split('.')[0]}_temp.tif"
                        rast.close()
                        # Write the padded data to a new raster file
                        with rasterio.open(out_path, "w", **profile) as dst:
                            dst.write(padded_data)
                            dst.close()
                    path_in = tmp_path
                    
                    rm_temp_files=True

                first_file = files[0]
                first_file_path = os.path.join(path_in, first_file)
                first_file_path, corr = harmonize_crs(first_file_path, ref_filepath, compress_lzw=compress_lzw)
                if corr:
                    rm_temp_files = True
                path_out = os.path.join(out_dir_path, first_file.split('.')[0] + f"{suffix}.tif")
                CR_info = call_arosics(first_file_path, ref_filepath, path_out=path_out, corr_type=corr_type, mp=mp, window_size=window_size, window_pos=window_pos, max_shift=max_shift, max_iter=max_iter, min_reliability=min_reliability, grid_res=grid_res, save_vector_plot=save_vector_plot, save_data=save_data)

                for file in files[1:]:
                    current_file_path = os.path.join(path_in, file)
                    current_file_path, corr = harmonize_crs(current_file_path, ref_filepath, compress_lzw=compress_lzw)
                    if corr:
                        rm_temp_files = True
                    path_out = os.path.join(out_dir_path, file.split('.')[0] + f"{suffix}.tif")              #f'_aligned_{corr_type}.tif'
                    DS = DESHIFTER(current_file_path, CR_info, path_out=path_out, fmt_out="GTIFF")
                    DS.correct_shifts()
        else:
            raise ValueError(f"The specified path '{path_in}' is not a file nor a directory.")
        
    finally:
        print("rm temp files : ", rm_temp_files)
        print("tmp_path : ", tmp_path)
        # Deletes temp files even if an error occurs
        if rm_temp_files and "_temp" in tmp_path:             # additionnal verif just to be sure
            shutil.rmtree(tmp_path)
    return CR_info

    
    
    
    

if __name__ == '__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('--path_in', type=str)
    parser.add_argument('--ref_filepath',type=str)
    parser.add_argument('--out_dir_path', type=str)
    parser.add_argument('--corr_type', type=str, default='global')
    parser.add_argument('--mp', default=None)
    parser.add_argument('--max_shift', type=int, default=250)
    parser.add_argument('--max_iter', type=int, default=5)
    parser.add_argument('--ws', default=None)
    parser.add_argument('--wp', type=parse_tuple, default=(None, None))
    parser.add_argument('--min_reliability', type=int, default=60)
    parser.add_argument('--grid_res', type=int, default=None)
    parser.add_argument('--apply_matrix', default=False)
    parser.add_argument('--save_plot', default=False)
    parser.add_argument('--save_data', default=True)
    parser.add_argument('--compress_lzw', default=False)
    parser.add_argument('--suffix', type=str, default="")
    args = parser.parse_args()

    if len(sys.argv) > 1:
        print(args)
        complete_arosics_process(path_in = args.path_in,
                                ref_filepath = args.ref_filepath, 
                                out_dir_path = args.out_dir_path, 
                                corr_type = args.corr_type, 
                                mp = args.mp,
                                max_shift = args.max_shift,
                                max_iter = args.max_iter,
                                grid_res = args.grid_res,
                                min_reliability = args.min_reliability,
                                window_pos = args.wp,
                                window_size = args.ws,
                                apply_matrix = args.apply_matrix,
                                save_data = args.save_data,
                                save_vector_plot = args.save_plot,
                                compress_lzw = args.compress_lzw,
                                suffix = args.suffix,
                                )