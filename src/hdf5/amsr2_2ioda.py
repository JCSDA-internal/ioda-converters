#!/usr/bin/env python3

#
# (C) Copyright 2020-2023 UCAR
#
# This software is licensed under the terms of the Apache Licence Version 2.0
# which can be obtained at http://www.apache.org/licenses/LICENSE-2.0.
#


"""
Python code to ingest hdf5 AMSR/2 data
"""

import argparse
from datetime import datetime, timedelta
import os.path
import sys

import h5py
import numpy as np

import pyiodaconv.ioda_conv_engines as iconv
from pyiodaconv.orddicts import DefaultOrderedDict
from pyiodaconv.def_jedi_utils import set_metadata_attributes, set_obspace_attributes
from pyiodaconv.def_jedi_utils import compute_scan_angle
from pyiodaconv.def_jedi_utils import concat_obs_dict
from pyiodaconv.def_jedi_utils import iso8601_string
from pyiodaconv.def_jedi_utils import float_missing_value, int_missing_value, long_missing_value

metaDataName = iconv.MetaDataName()
obsValName = iconv.OvalName()

# globals
GCOMW_WMO_sat_ID = 122
GPM_WMO_sat_ID = 288

GlobalAttrs = {
    "platformCommonName": "AMSR2",
    "platformLongDescription": "AMSR-2 Brightness Temperature Data",
    "sensorCentralFrequency": "[6.925V, 6.925H, 7.3V, 7.3H, 10.65V, 10.65H, 18.7V, 18.7H, 23.8V, 23.8H, 36.5V, 36.5H, 89.0V, 89.0H]"
}

locationKeyList = [
    ("latitude", "float"),
    ("longitude", "float"),
    ("dateTime", "long"),
]

epoch = datetime.fromisoformat(iso8601_string[14:-1])


def main(args):

    output_filename = args.output
    dtg = None
    if args.date:
        dtg = datetime.strptime(args.date, '%Y%m%d%H')

    input_files = [(i) for i in args.input]
    # initialize
    obs_data = {}
    # read / process files in parallel
#   with ProcessPoolExecutor(max_workers=args.threads) as executor:
#       for file_obs_data in executor.map(get_data_from_files, input_files):
#           if not file_obs_data:
#               print("INFO: non-nominal file skipping")
#               continue
#           if obs_data:
#               concat_obs_dict(obs_data, file_obs_data)
#           else:
#               obs_data = file_obs_data

    # sensorChannelNumber is Channel-dimension metadata (not per-Location).
    # concat_obs_dict appends every key, which would duplicate the channel list
    # and leave DimDict['Channel'] inconsistent with brightnessTemperature.
    channel_key = ('sensorChannelNumber', metaDataName)

    for afile in input_files:
        file_obs_data = get_data_from_files(afile)
        if not file_obs_data:
            print("INFO: non-nominal file skipping")
            continue
        if obs_data:
            if not np.array_equal(obs_data[channel_key], file_obs_data[channel_key]):
                raise ValueError(
                    'Inconsistent sensorChannelNumber across AMSR2 input files: '
                    f'{obs_data[channel_key]} vs {file_obs_data[channel_key]}')
            # Keep channel metadata out of concat_obs_dict (same idea as irs_2ioda).
            channels = obs_data.pop(channel_key)
            file_obs_data.pop(channel_key)
            concat_obs_dict(obs_data, file_obs_data)
            obs_data[channel_key] = channels
        else:
            obs_data = file_obs_data

    nlocs_int = np.array(len(obs_data[('latitude', metaDataName)]), dtype='int64')
    nlocs = nlocs_int.item()
    nchans = len(obs_data[channel_key])

    # concat_obs_dict uses np.append without an axis, which flattens the
    # (Location, Channel) brightnessTemperature arrays. Restore that shape so
    # the IODA writer receives Location-major (nlocs, nchans) data.
    for tb_key in (('brightnessTemperature', 'ObsValue'),
                   ('brightnessTemperature', 'ObsError'),
                   ('brightnessTemperature', 'PreQC')):
        size = np.size(obs_data[tb_key])
        if size != nlocs * nchans:
            raise ValueError(
                f'{tb_key}: {size} values, expected nlocs*nchans = {nlocs}*{nchans}')
        obs_data[tb_key] = np.reshape(obs_data[tb_key], (nlocs, nchans))

    # prepare global attributes we want to output in the file,
    # in addition to the ones already loaded in from the input file
    if dtg:
        GlobalAttrs['datetimeReference'] = dtg.strftime("%Y-%m-%dT%H:%M:%SZ")
    GlobalAttrs['converter'] = os.path.basename(__file__)

    # pass parameters to the IODA writer
    VarDims = {
        'brightnessTemperature': ['Location', 'Channel'],
        'sensorChannelNumber': ['Channel'],
    }

    DimDict = {
        'Location': nlocs,
        'Channel': obs_data[('sensorChannelNumber', metaDataName)],
    }
    writer = iconv.IodaWriter(output_filename, locationKeyList, DimDict)

    VarAttrs = DefaultOrderedDict(lambda: DefaultOrderedDict(dict))
    set_obspace_attributes(VarAttrs)
    set_metadata_attributes(VarAttrs)

    # k = 'brightnessTemperature'
    # VarAttrs[(k, 'ObsValue')]['_FillValue'] = float_missing_value
    # VarAttrs[(k, 'ObsError')]['_FillValue'] = float_missing_value
    # VarAttrs[(k, 'PreQC')]['_FillValue'] = int_missing_value
    # VarAttrs[(k, 'ObsValue')]['units'] = 'K'
    # VarAttrs[(k, 'ObsError')]['units'] = 'K'
    # VarAttrs[(k, 'PreQC')]['units'] = 'unitless'

    # final write to IODA file
    writer.BuildIoda(obs_data, VarDims, VarAttrs, GlobalAttrs)


def get_data_from_files(afile):

    # allocate space for output depending on which variables are to be saved
    obs_data = init_obs_loc()

    f = h5py.File(afile, 'r')
    obs_data = get_data(f, obs_data)
    f.close()

    return obs_data


def get_data(f, obs_data):

    # f.attrs['FileHeader']
    # \nSatelliteName=GCOMW1;
    # WMO_sat_ID = get_WMO_satellite_ID(f.attrs['ShortName'].decode("utf-8"))
    sensor = f.attrs['SensorShortName'].item()
    WMO_sat_ID = get_wmo_id(f.attrs['PlatformShortName'].item())
    nscans = np.shape(f['Latitude of Observation Point for 89A'][:, ::2])[0]
    nbeam_pos = np.shape(f['Latitude of Observation Point for 89A'][:, ::2])[1]
    nchans = 14
    # beam position or sampling across scan 243 for lower frequencies 486 for 89GHz
    obs_data[('latitude', metaDataName)] = np.array(f['Latitude of Observation Point for 89A'][:, ::2], dtype='float32').flatten()
    obs_data[('longitude', metaDataName)] = np.array(f['Longitude of Observation Point for 89A'][:, ::2], dtype='float32').flatten()
    # use latitude length to define total number of pixels
    nlocs = len(obs_data[('latitude', metaDataName)])
    # start at channel 5 as lowest frequencies are not included
    obs_data[('sensorChannelNumber', metaDataName)] = np.array(np.arange(nchans)+1, dtype='int32')
    k = 'sensorScanPosition'
    obs_data[(k, metaDataName)] = np.tile(np.arange(nbeam_pos, dtype='int32')+1, (nscans, 1)).flatten()
    k = 'sensorZenithAngle'   # ~55 degrees
    obs_data[(k, metaDataName)] = np.array(f['Earth Incidence']*f['Earth Incidence'].attrs['SCALE FACTOR'][0], dtype='float32').flatten()
    instr_scan_ang = obs_data[(k, metaDataName)]
    k = 'sensorAzimuthAngle'
    obs_data[(k, metaDataName)] = np.array(f['Earth Azimuth']*f['Earth Azimuth'].attrs['SCALE FACTOR'][0], dtype='float32').flatten()
    # get sun zenith angle from weird  "Sun Elevation" which is defined as Solar Zenith Angle - Satellite Zenith Angle
    # add back Satellite Zenith to give required Solar Zenith Angle!
    k = 'solarZenithAngle'
    obs_data[(k, metaDataName)] = np.array(f['Sun Elevation']*f['Sun Elevation'].attrs['SCALE FACTOR'][0], dtype='float32').flatten()
    obs_data[(k, metaDataName)] += obs_data[('sensorZenithAngle', metaDataName)]
    k = 'solarAzimuthAngle'
    obs_data[(k, metaDataName)] = np.array(f['Sun Azimuth']*f['Sun Azimuth'].attrs['SCALE FACTOR'][0], dtype='float32').flatten()
    orbit_direction = f.attrs['OrbitDirection'].item()
    iasc = get_asc_dsc(orbit_direction)
    obs_data[('satelliteAscendingFlag', metaDataName)] = np.full((nlocs), iasc, dtype='int32')
    obs_data[('satelliteIdentifier', metaDataName)] = np.full((nlocs), WMO_sat_ID, dtype='int32')
    # compute view angle
    sat_altitude = np.empty_like(instr_scan_ang)
    sat_altitude[:] = f.attrs['SatelliteAltitude'].item().strip('km')
    sat_altitude *= 1000.
    obs_data[('sensorViewAngle', metaDataName)] = compute_scan_angle(
        sat_altitude,
        instr_scan_ang)

    obs_data[('dateTime', metaDataName)] = np.array(get_epoch_time(f, nbeam_pos), dtype='int64')

    nlocs = len(obs_data[('latitude', metaDataName)])
    k = 'brightnessTemperature'
    # have to reorder the channel axis to be last then merge ( nscans x nspots = nlocs )
    channel_name = ['Brightness Temperature (6.9GHz,V)',
                    'Brightness Temperature (6.9GHz,H)',
                    'Brightness Temperature (7.3GHz,V)',
                    'Brightness Temperature (7.3GHz,H)',
                    'Brightness Temperature (10.7GHz,V)',
                    'Brightness Temperature (10.7GHz,H)',
                    'Brightness Temperature (18.7GHz,V)',
                    'Brightness Temperature (18.7GHz,H)',
                    'Brightness Temperature (23.8GHz,V)',
                    'Brightness Temperature (23.8GHz,H)',
                    'Brightness Temperature (36.5GHz,V)',
                    'Brightness Temperature (36.5GHz,H)',
                    'Brightness Temperature (89.0GHz-A,V)',
                    'Brightness Temperature (89.0GHz-A,H)']
    obs_data[(k, "ObsValue")] = np.transpose(
        (np.array(f[channel_name[0]]*f[channel_name[0]].attrs['SCALE FACTOR'][0], dtype='float32').flatten(),
         np.array(f[channel_name[1]]*f[channel_name[1]].attrs['SCALE FACTOR'][0], dtype='float32').flatten(),
         np.array(f[channel_name[2]]*f[channel_name[2]].attrs['SCALE FACTOR'][0], dtype='float32').flatten(),
         np.array(f[channel_name[3]]*f[channel_name[3]].attrs['SCALE FACTOR'][0], dtype='float32').flatten(),
         np.array(f[channel_name[4]]*f[channel_name[4]].attrs['SCALE FACTOR'][0], dtype='float32').flatten(),
         np.array(f[channel_name[5]]*f[channel_name[5]].attrs['SCALE FACTOR'][0], dtype='float32').flatten(),
         np.array(f[channel_name[6]]*f[channel_name[6]].attrs['SCALE FACTOR'][0], dtype='float32').flatten(),
         np.array(f[channel_name[7]]*f[channel_name[7]].attrs['SCALE FACTOR'][0], dtype='float32').flatten(),
         np.array(f[channel_name[8]]*f[channel_name[8]].attrs['SCALE FACTOR'][0], dtype='float32').flatten(),
         np.array(f[channel_name[9]]*f[channel_name[9]].attrs['SCALE FACTOR'][0], dtype='float32').flatten(),
         np.array(f[channel_name[10]]*f[channel_name[10]].attrs['SCALE FACTOR'][0], dtype='float32').flatten(),
         np.array(f[channel_name[11]]*f[channel_name[11]].attrs['SCALE FACTOR'][0], dtype='float32').flatten(),
         np.array(f[channel_name[12]][:, ::2]*f[channel_name[12]].attrs['SCALE FACTOR'][0], dtype='float32').flatten(),
         np.array(f[channel_name[13]][:, ::2]*f[channel_name[13]].attrs['SCALE FACTOR'][0], dtype='float32').flatten()))
    obs_data[(k, "ObsError")] = np.full((nlocs, nchans), 5.0, dtype='float32')
    obs_data[(k, "PreQC")] = np.full((nlocs, nchans), 0, dtype='int32')

    # check some global satellite geometry will compress all data using this
    chk_geolocation = (obs_data[('latitude', metaDataName)] > 90) | (obs_data[('latitude', metaDataName)] < -90) | \
        (obs_data[('longitude', metaDataName)] > 180) | (obs_data[('longitude', metaDataName)] < -180) | \
        (obs_data[('sensorZenithAngle', metaDataName)] > 80) | (obs_data[('sensorZenithAngle', metaDataName)] < 0)

    obs_data[('latitude', metaDataName)][chk_geolocation] = float_missing_value
    obs_data[('longitude', metaDataName)][chk_geolocation] = float_missing_value
    obs_data[('sensorZenithAngle', metaDataName)][chk_geolocation] = float_missing_value

    obs_key = ("brightnessTemperature", "ObsValue")
    # need to reformulate
    # obs_data = set_missing_value(f, obs_key, obs_data)

    return obs_data


def set_missing_value(f, obs_key, obs_data):

    # <HDF5 dataset "Scan Data Quality": shape (2035, 512), type "|u1">
    # f['Scan Data Quality'][0,:]

    # use quality word to set missing values
    chk_ob = np.array(f['Scan Data Quality']).flatten()
    for ich in nchan:
        obs_data[obs_key][:, ich][chk_ob] = float_missing_value

    # now reduce size if channels are flagged
    tb_key = 'brightnessTemperature'
    good = (obs_data[(tb_key, obsValName)][:, 0] != float_missing_value) & \
        (obs_data[(tb_key, obsValName)][:, 2] != float_missing_value) & \
        (obs_data[(tb_key, obsValName)][:, 4] != float_missing_value) & \
        (obs_data[(tb_key, obsValName)][:, 6] != float_missing_value) & \
        (obs_data[(tb_key, obsValName)][:, 8] != float_missing_value)
    for k in obs_data:
        if metaDataName in k[1] and 'sensorChannelNumber' not in k[0]:
            obs_data[k] = obs_data[k][good]     # [::24] ## add as skip
        elif tb_key in k[0]:
            obs_data[k] = obs_data[k][good, :]  # [::24] ## add as skip

    return obs_data


def get_asc_dsc(orbitDirection):
    # from JAXA gportal files formatted like so
    # f.attrs['OrbitDirection'].item()
    # print(f'   orbitDirection: {orbitDirection}')
    if orbitDirection == 'Ascending':
        iasc = 1
    elif orbitDirection == 'Descending':
        iasc = 0
    else:
        print(f' ... WARNING ... can not determine ascending or descending from file attribute')
        iasc = None
    return iasc


def get_wmo_id(platform):
    if platform == 'GCOM-W1':
        WMO_sat_ID = GCOMW_WMO_sat_ID
    else:
        print(' ... could not find PlatformShortName as file attribute')
        return None
    return WMO_sat_ID


def get_epoch_time(f, nbeam_pos):

    # k: ObservationStartDateTime item: 2022-02-16T00:40:51.967Z
    # isoformat            '2015-02-04T20:55:08.914461+00:00'
    # dtgObj = datetime.datetime.fromisoformat(f.attrs['ObservationStartDateTime'].item()[:-1])

    # why 1993 JAXA
    base_date = datetime(1993, 1, 1)
    time_offset_short = [base_date + timedelta(seconds=isec) for isec in f['Scan Time']]
    time_offset = []
    for adate in time_offset_short:
        # need to add replication by nbeam_pos
        for _ in range(nbeam_pos):
            time_offset.append(adate.timestamp())

    return time_offset


def init_obs_loc():
    obs = {
        ('brightnessTemperature', "ObsValue"): [],
        ('brightnessTemperature', "ObsError"): [],
        ('brightnessTemperature', "PreQC"): [],
        ('satelliteIdentifier', metaDataName): [],
        ('sensorChannelNumber', metaDataName): [],
        ('latitude', metaDataName): [],
        ('longitude', metaDataName): [],
        ('dateTime', metaDataName): [],
        ('sensorScanPosition', metaDataName): [],
        ('sensorZenithAngle', metaDataName): [],
        ('sensorAzimuthAngle', metaDataName): [],
        ('sensorViewAngle', metaDataName): [],
        ('solarAzimuthAngle', metaDataName): [],
        ('satelliteAscendingFlag', metaDataName): [],
    }
# ('solarZenithAngle', metaDataName): [],

    return obs


if __name__ == "__main__":

    parser = argparse.ArgumentParser(
        description=(
            'Reads the satellite data '
            ' convert into IODA formatted output files. '
            ' Multiple files are concatenated')
    )

    required = parser.add_argument_group(title='required arguments')
    required.add_argument(
        '-i', '--input',
        help="path of satellite observation input file(s)",
        type=str, nargs='+', required=True)
    optional = parser.add_argument_group(title='optional arguments')
    optional.add_argument(
        '-j', '--threads',
        help='multiple threads can be used to load input files in parallel.'
             ' (default: %(default)s)',
        type=int, default=1)
    optional.add_argument(
        '-o', '--output',
        help='path to output ioda file',
        type=str, default=os.path.join(os.getcwd(), 'output.nc4'))
    optional.add_argument(
        '-d', '--date',
        metavar="YYYYMMDDHH",
        help="base date for the center of the window",
        type=str, default=None)

    args = parser.parse_args()

    main(args)
