#!/usr/bin/env python3

"""
Convert ionosonde ascii (GIRO EDP) files to IODA, keeping only the F2-layer
peak parameters (hmF2, foF2, nmF2 and their uncertainties) as ObsValues.

Input format is the same as for ionosonde_ascii2ioda.py.  Unlike that
converter, the electron density and critical frequency profiles are not
written; each profile header becomes a single location.
"""

import sys
import os
import time
from datetime import datetime, timezone
import numpy as np
import logging

# These modules need the path to lib-python modules
import pyiodaconv.ioda_conv_engines as iconv
from pyiodaconv.orddicts import DefaultOrderedDict
from pyiodaconv.def_jedi_utils import epoch

os.environ["TZ"] = "UTC"

# Variables written to the ObsValue group: (name, dtype, units, long_name)
obsVarList = [("hmF2", "float", "km", "height of the F2 peak electron density"),
              ("foF2", "float", "MHz", "critical plasma frequency of F2 region"),
              ("foF2Uncertainty", "float", "MHz", "uncertainty of the critical plasma frequency of F2 region"),
              ("nmF2", "float", "m-3", "peak electron density in F2 region"),
              ("nmF2Uncertainty", "float", "m-3", "uncertainty in the peak electron density in F2 region")]

obs_keys = [o_item[0] for o_item in obsVarList]

# MetaData variables: (name, dtype, units)
locationKeyList = [("latitude", "float", "degrees_north"),
                   ("longitude", "float", "degrees_east"),
                   ("dateTime", "long", "seconds since 1970-01-01T00:00:00Z"),
                   ("stationIdentifier", "string", "")]

meta_keys = [m_item[0] for m_item in locationKeyList]

metaDataName = iconv.MetaDataName()
obsValName = iconv.OvalName()
qcName = iconv.OqcName()

float_missing_value = iconv.get_default_fill_val(np.float32)
int_missing_value = iconv.get_default_fill_val(np.int32)
long_missing_value = iconv.get_default_fill_val(np.int64)
string_missing_value = '_'

missing_vals = {'string': string_missing_value,
                'integer': int_missing_value,
                'long': long_missing_value,
                'float': float_missing_value}
dtypes = {'string': object,
          'integer': np.int32,
          'long': np.int64,
          'float': np.float32}


def main(args):

    file_names = args.input
    output_file = args.output

    start_time = time.time()

    data = init_data_dict()
    for fname in file_names:
        logging.info(f"Reading file:  {fname}")
        file_data = read_file(fname)
        for key in meta_keys + obs_keys:
            data[key].extend(file_data[key])

    nlocs = len(data['dateTime'])
    if nlocs == 0:
        logging.error("No data to write, stopping execution.")
        sys.exit()
    logging.info(f" found a total of {nlocs} observations")

    dtg = datetime.fromtimestamp(data['dateTime'][0], tz=timezone.utc)
    datetimeRef = dtg.strftime('%Y-%m-%dT%H:%M:%SZ')

    GlobalAttrs = {
        'converter': os.path.basename(__file__),
        'ioda_version': 3,
        'description': 'Ionosonde F2-layer peak parameters',
        'source': 'GlobalIonosphereRadioObservatory',
        'sourceFiles': ", ".join(file_names),
        'datetimeReference': datetimeRef
    }

    DimDict = {'Location': nlocs}

    varDims = {}
    for key in obs_keys:
        varDims[key] = ['Location']

    varAttrs = DefaultOrderedDict(lambda: DefaultOrderedDict(dict))

    # MetaData units and FillValues
    for key, dtype, units in locationKeyList:
        if units:
            varAttrs[(key, metaDataName)]['units'] = units
        varAttrs[(key, metaDataName)]['_FillValue'] = missing_vals[dtype]

    # ObsValue / PreQC attributes
    for key, dtype, units, long_name in obsVarList:
        varAttrs[(key, obsValName)]['units'] = units
        varAttrs[(key, obsValName)]['long_name'] = long_name
        varAttrs[(key, obsValName)]['coordinates'] = 'longitude latitude'
        varAttrs[(key, obsValName)]['_FillValue'] = missing_vals[dtype]
        varAttrs[(key, qcName)]['coordinates'] = 'longitude latitude'
        varAttrs[(key, qcName)]['_FillValue'] = int_missing_value

    # Fill the final IODA data
    ioda_data = {}
    for key, dtype, _ in locationKeyList:
        ioda_data[(key, metaDataName)] = np.array(data[key], dtype=dtypes[dtype])
    for key, dtype, _, _ in obsVarList:
        values = np.array(data[key], dtype=dtypes[dtype])
        ioda_data[(key, obsValName)] = values
        ioda_data[(key, qcName)] = apply_gross_quality_control(values, qc_strict=args.qc_strict)

    logging.debug("Writing file: " + output_file)

    # setup the IODA writer and write everything out.
    writer = iconv.IodaWriter(output_file, locationKeyList, DimDict)
    writer.BuildIoda(ioda_data, varDims, varAttrs, GlobalAttrs)

    logging.info("--- {:9.4g} total seconds ---".format(time.time() - start_time))


def read_file(file_name):
    #####################################################
    # Only the profile header is used (example):
    #   hmf2    fof2    conf         nmf2         conf     lat     lon
    # 228.44    5.33    0.01   0.3519E+12   0.9680E+09   45.07  276.44 AQI=3 AL945_2020277203000 Problem ...
    # Each header line following a "hmf2" comment line is one location.
    #####################################################

    local_data = init_data_dict()

    with open(file_name, 'r') as file:
        lines = file.readlines()

    for i, line in enumerate(lines[:-1]):
        if not line.split() or line.split()[0].lower() != 'hmf2':
            continue
        record = parse_header(lines[i + 1])
        if record is None:
            logging.warning(f"Could not parse header in {file_name}: {lines[i + 1].strip()}")
            continue
        for key in meta_keys + obs_keys:
            local_data[key].append(record[key])

    return local_data


def parse_header(line):
    fields = line.split()
    try:
        hmf2, fof2, conf_fof2, nmf2, conf_nmf2, lat, lon = map(float, fields[:7])
        launchID = next(f for f in fields[7:] if '_' in f)
        stationID, launchTime = launchID.split('_')
        dtg = datetime.strptime(launchTime, '%Y%j%H%M%S').replace(tzinfo=timezone.utc)
    except (ValueError, StopIteration):
        return None

    def valid(x):
        # negative values (e.g. -99) denote missing data
        return x if x >= 0 else float_missing_value

    return {'latitude': lat,
            'longitude': lon,
            'dateTime': np.int64(round((dtg - epoch).total_seconds())),
            'stationIdentifier': stationID,
            'hmF2': valid(hmf2),
            'foF2': valid(fof2),
            'foF2Uncertainty': valid(conf_fof2),
            'nmF2': valid(nmf2),
            'nmF2Uncertainty': valid(conf_nmf2)}


def apply_gross_quality_control(values, qc_strict=False):
    # if strict quality-control is requested flag missing/non-physical values
    qc = np.zeros(values.shape, dtype=np.int32)
    if qc_strict:
        qc = np.where((values < 0) | (values == float_missing_value), 1, 0).astype(np.int32)
    return qc


def init_data_dict():
    return {key: [] for key in meta_keys + obs_keys}


if __name__ == "__main__":

    from argparse import ArgumentParser

    parser = ArgumentParser(
        description=('Read ionosonde ascii (EDP) files and convert the F2-layer'
                     ' peak parameters into an IODA output file')
    )

    required = parser.add_argument_group(title='required arguments')
    required.add_argument('-i', '--input', nargs='+',
                          action='store', default=None, required=True,
                          help='input files')
    required.add_argument('-o', '--output',
                          action='store', default=None, required=True,
                          help='output file')

    optional = parser.add_argument_group(title='optional arguments')
    optional.add_argument('--debug', action='store_true', default=False,
                          help='enable debug messages')
    optional.add_argument('--quality-control', action='store_true',
                          default=False, dest='qc_strict',
                          help='add PreQC values')
    optional.add_argument('--verbose', action='store_true', default=False,
                          help='enable verbose debug messages')

    args = parser.parse_args()

    if args.debug:
        logging.basicConfig(level=logging.INFO)
    elif args.verbose:
        logging.basicConfig(level=logging.DEBUG)
    else:
        logging.basicConfig(level=logging.ERROR)

    for file_name in args.input:
        if not os.path.isfile(file_name):
            parser.error(f'Input (-i option) file: {file_name} does not exist')

    main(args)
