#!/usr/bin/env python3
# Copyright The Tomorrow Companies Inc. 2025-2026
"""Convert Tomorrow.io TMS and TROPICS L1B files to IODA.

This script reads granules with h5py and writes a corresponding IODA file.
"""

import os

# Set before numpy is imported. OneAPI-built NumPy can fail its CPU-feature
# probe on AVX-512 hosts.
os.environ.setdefault('NPY_DISABLE_CPU_FEATURES', 'AVX512_SKX')
os.environ.setdefault('TZ', 'UTC')

import argparse
import subprocess
import sys
import traceback
from datetime import datetime, timedelta, timezone

import h5py
import numpy as np

# CMake's configure_file fills these in build/bin. In the source tree they stay as-is.
BUILD_VERSION = '@PROJECT_VERSION@'
BUILD_GIT_HASH = '@GIT_HASH@'
BUILD_GIT_REFSPEC = '@GIT_REFSPEC@'

V2_GROUPS = ('QC', 'time', 'navigation', 'calibration', 'Ancillary')
NCHANNELS = 12
FLOAT_FILL = np.float32(-999)
ECLIPSE_FILL = np.float32(-99999)
UINT_FILL = np.int32(255)
INT_FILL = np.int32(65535)
ID_FILL = np.int32(999)
TIME_FILL = np.int64(0)

TROPICS_L1B = 'TROPICS_L1B'
TIO_L1B = 'TIO_L1B'
TIO_L1BR = 'TIO_L1BR'
TIO_L1C = 'TIO_L1C'

TROPICS_IDS = {
    'TROPICS01': 709,
    'TROPICS03': 228,
    'TROPICS05': 263,
    'TROPICS06': 264,
    'TROPICS07': 284,
}

# Product versions with test coverage. Anything else is refused rather than guessed at.
SUPPORTED_VERSIONS = {
    TROPICS_L1B: ('V05-02',),
    TIO_L1B: ('V00-06', 'V00-07', 'V01-00', 'V02-00'),
    TIO_L1BR: ('V00-06', 'V00-07', 'V01-00', 'V01-01'),
    TIO_L1C: ('V00-03',),
}

TIO_FREQ_GHZ = np.array(
    [91.65, 118.75, 118.75, 118.75, 118.75, 118.75,
     118.75, 118.75, 184.41, 186.51, 190.31, 204.8],
    dtype=np.float64)
TROPICS_FREQ_GHZ = np.array(
    [91.655, 114.50, 115.95, 116.65, 117.25, 117.80,
     118.24, 118.58, 184.41, 186.51, 190.31, 204.80],
    dtype=np.float64)

UNITS = {
    'dateTime': 'seconds since 1970-01-01T00:00:00Z',
    'latitude': 'degrees_north',
    'longitude': 'degrees_east',
    'sensorLatitude': 'degrees_north',
    'sensorLongitude': 'degrees_east',
    'sensorAzimuthAngle': 'degrees',
    'sensorViewAngle': 'degrees',
    'sensorZenithAngle': 'degrees',
    'solarAzimuthAngle': 'degrees',
    'solarZenithAngle': 'degrees',
    'lunarAzimuthAngle': 'degrees',
    'lunarZenithAngle': 'degrees',
    'solarBetaAngle': 'degrees',
    'attitudeErrorDeg': 'degrees',
    'attitudeErrorDeg_ADC': 'degrees',
    'attitudeErrorDeg_ASIC': 'degrees',
    'orbitAngle': 'degrees',
    'nadirPointingAngle': 'degrees',
    'spacecraftYawAngle': 'degrees',
    'spacecraftPitchAngle': 'degrees',
    'spacecraftRollAngle': 'degrees',
    'brightnessTemperature': 'K',
    'cloudClearFraction': '1',
    'landAreaFraction': '1',
    'ICT_emissivity': '1',
    'snowIceFraction': '1',
    'numberOfGPSSats': '1',
    'numberOfGPSSats_ADC': '1',
    'numberOfGPSSats_ASIC': '1',
    'NEDT_DS': 'K',
    'NEDT_ICT': 'K',
    'NEDT_ND': 'K',
    'antennaTemperature_ICT': 'K',
    'elevation': 'm',
    'snowDepth': 'm',
    'instrumentTemperature_WF_RFE': 'degrees Celsius',
    'instrumentTemperature_G_RFE': 'degrees Celsius',
    'instrumentTemperature_ICT1': 'degrees Celsius',
    'instrumentTemperature_ICT2': 'degrees Celsius',
    'instrumentTemperature_ICT3': 'degrees Celsius',
    'instrumentTemperature_ICT4': 'degrees Celsius',
    'timeInEclipse': 'seconds',
    'timeSinceEclipse': 'seconds',
    'timeSinceLastTerminatorCrossing': 'seconds',
    'timeToNextTerminatorCrossing': 'seconds',
    'timeSinceNightToDayTerminatorCrossing': 'hours',
    'sensorCentralFrequency': 'Hz',
}

# description and long_name attributes written by the C++ ObsGroup creator.
VARIABLE_ATTRS = {
    'satelliteAscendingFlag': {
        'description': 'True if in descending portion of orbit.',
        'long_name': 'Ascending/Descending flag',
    },
    'coldCalibrationFlag': {
        'description': 'Outlier detection flag for deep space calibration spots.',
        'long_name': 'Cold Calibration Spot Flag',
    },
    'dayOrNightQualifier': {
        'description': 'True if earth is between the sun and spacecraft.',
        'long_name': 'Day/Night flag',
    },
    'spacecraftManeuverFlag': {
        'description': 'True if the spacecraft is in an active maneuver.',
        'long_name': 'Spacecraft maneuver flag',
    },
    'nonOceanFlag': {
        'description': '0 is ocean, 1 is land, coastline, or undefined. Uses ch 1 spot.',
        'long_name': 'Non-ocean Flag',
    },
    'payloadOrientationFlag': {
        'description': 'True if spacecraft is flying payload-first.',
        'long_name': 'Payload Orientation flag',
    },
    'intrusionFlag': {
        'description': 'Set to 1 if potential solar/lunar intrusion.',
    },
    'hotCalibrationFlag': {
        'description': 'Set to 1 if hot calibration is inconsistent.',
    },
    'compositePreQCFlag': {
        'description': 'Set to 1 if this observation has failed one or more upstream checks.',
    },
    'multiMask': {
        'description': '1=clear land; 2=cloudy ocean; 3=clear ocean, 4=cloudy land',
        'long_name': 'Combined land/ocean/cloud mask derived from channel 1.',
    },
    'cloudClearFraction': {
        'description': ("Cloud-clear fraction of each spot from time-matched geostationary "
                        "satellite cloud mask, weighted by each channel's antenna pattern"),
        'long_name': 'Cloud-clear fraction',
    },
    'ICTCalibrationFlag': {
        'description': 'Outlier detection flag for internal calibration target spots.',
        'long_name': 'Internal Calibration Target Spot Flag',
    },
    'lunarIntrusionFlag': {
        'description': ('True if there is a lunar intrusion into the cold space '
                        'or noise diode calibration sectors.'),
        'long_name': 'Lunar intrusion flag',
    },
    'NDCalibrationFlag': {
        'description': 'Outlier detection flag for noise diode calibration spots.',
        'long_name': 'Noise Diode Calibration Spot Flag',
    },
    'solarIntrusionFlag': {
        'description': ('True if there is a solar intrusion into the cold space '
                        'or noise diode calibration sectors.'),
        'long_name': 'Solar intrusion flag',
    },
    'landAreaFraction': {
        'description': "Land fraction weighted by each channel's antenna pattern",
        'long_name': 'Land fraction',
    },
    'starTrackerStatus': {
        'description': 'Star Tracker Attitude Status (0=OK,1=Pending,2=Bad,3=Too_Few_Stars)',
    },
    'ICT_emissivity': {
        'description': ('Effective emissivity of the internal calibration target, '
                        'determined using the noise diode and averaged over 30 scans'),
        'long_name': 'Internal calibration target emissivity',
    },
    'combinedQualityFlag': {
        'description': ('Bit 1 (value 1): reserved, Bit 2 (2): non-ocean, Bit 3 (4): Outlier timestamp, '
                        'Bit 4 (8): RFI, Bit 5 (16): ICT-ND consistency, Bit 6 (32): Attitude Quality, '
                        'Bit 7 (64): flagICTCal, Bit 8 (128): flagNDCal, Bit 9 (256): flagColdCal, '
                        'Bit 10 (512): flagPLOrientation, Bit 11 (1024): flagDayNight, '
                        'Bit 12 (2048): flagAscDesc, Bit 13 (4096): flagManeuver, '
                        'Bit 14 (8192): flagSolarIntrusion, Bit 15 (16384): flagLunarIntrusion. '
                        'Read from L1B-TBR, or derived from L1B-TB using the TBR rules.'),
        'long_name': 'Combined Quality Flag',
    },
    'elevation': {
        'description': "Surface elevation weighted by each channel's antenna pattern",
    },
    'ICT_ND_ConsistencyFlag': {
        'description': 'Internal Cal Target - Noise Diode Consistency Flag',
        'long_name': 'Internal Cal Target - Noise Diode Consistency Flag',
    },
    'outlierTimestampFlag': {
        'description': ('1 if original spot time stamp was NaN or deviates more than 10% from expected '
                        'value. These timestamps are replaced with interpolated values.'),
        'long_name': 'Outlier Timestamp flag',
    },
    'RFI_Flag': {
        'description': ('1 when either spacecraft or ground-source RFI is detected. Read '
                        'from L1B-TBR, or derived from L1B-TB using the TBR rules.'),
        'long_name': 'Radio Frequency Interference Flag',
    },
    'SDRTX_Flag': {
        'description': '1 when the software-defined radio on the TMS bus is in transmit mode.',
        'long_name': 'Software-defined Radio Transmit Flag',
    },
    'instrumentTemperature_WF_RFE': {
        'description': 'Temperature of the W/F-band Radiometer Front End',
    },
    'instrumentTemperature_G_RFE': {
        'description': 'Temperature of the G-band Radiometer Front End',
    },
    'instrumentTemperature_ICT1': {
        'description': 'Temperature of the first ICT thermistor',
    },
    'instrumentTemperature_ICT2': {
        'description': 'Temperature of the second ICT thermistor',
    },
    'instrumentTemperature_ICT3': {
        'description': 'Temperature of the third ICT thermistor',
    },
    'instrumentTemperature_ICT4': {
        'description': 'Temperature of the fourth ICT thermistor',
    },
    'snowDepth': {
        'description': "Surface snow depth weighted by each channel's antenna pattern",
        'long_name': 'Snow depth',
    },
    'snowIceFraction': {
        'description': "Snow and ice fraction weighted by each channel's antenna pattern",
        'long_name': 'Snow and ice fraction',
    },
    'attitudeInvalidFlag': {
        'description': '1 if spacecraft attitude is invalid.',
        'long_name': 'Invalid attitude flag',
    },
    'anomalousScanPeriodFlag': {
        'description': '1 if the ADC or ASIC timestamp span is outside 1.9 to 2.1 seconds.',
        'long_name': 'Anomalous scan period flag',
    },
    'ASICStatusFlag': {
        'description': '1 if the scan contains ASIC radiometer counts.',
        'long_name': 'ASIC data present flag',
    },
    'numberOfMissingSpots_ADC': {
        'description': 'Number of missing ADC spots in the scan.',
        'long_name': 'Number of missing ADC spots',
    },
    'numberOfMissingSpots_ASIC': {
        'description': 'Number of missing ASIC spots in the scan.',
        'long_name': 'Number of missing ASIC spots',
    },
    'noiseDiodeStatus_ADC': {
        'description': '0 if the ADC noise diode is off, 1 if it is on.',
        'long_name': 'ADC noise diode status',
    },
    'noiseDiodeStatus_ASIC': {
        'description': '0 if the ASIC noise diode is off, 1 if it is on.',
        'long_name': 'ASIC noise diode status',
    },
    'attitudeErrorDeg_ADC': {
        'long_name': 'Estimated attitude error, ADC timing',
    },
    'attitudeErrorDeg_ASIC': {
        'long_name': 'Estimated attitude error, ASIC timing',
    },
    'numberOfGPSSats_ADC': {
        'long_name': 'Number of GPS satellites, ADC timing',
    },
    'numberOfGPSSats_ASIC': {
        'long_name': 'Number of GPS satellites, ASIC timing',
    },
    'starTrackerStatus_ADC': {
        'description': 'Star Tracker Attitude Status (0=OK,1=Pending,2=Bad,3=Too_Few_Stars)',
        'long_name': 'Star tracker attitude status, ADC timing',
    },
    'starTrackerStatus_ASIC': {
        'description': 'Star Tracker Attitude Status (0=OK,1=Pending,2=Bad,3=Too_Few_Stars)',
        'long_name': 'Star tracker attitude status, ASIC timing',
    },
    'outlierTimestampFlag_ADC': {
        'long_name': 'Outlier timestamp flag, ADC timing',
    },
    'outlierTimestampFlag_ASIC': {
        'long_name': 'Outlier timestamp flag, ASIC timing',
    },
    'SDRTX_Flag_ADC': {
        'long_name': 'Software-defined radio transmit flag, ADC timing',
    },
    'SDRTX_Flag_ASIC': {
        'long_name': 'Software-defined radio transmit flag, ASIC timing',
    },
    'orbitAngle': {
        'description': ('Angle from the normalized ECEF position and velocity '
                        'z-components, atan2(position_z, velocity_z).'),
    },
    'nadirPointingAngle': {
        'description': ('Angle between the measured body-frame nadir vector and the '
                        'ideal nadir vector.'),
    },
    'timeInEclipse': {
        'description': ('Seconds from eclipse entry while the spacecraft is in '
                        'eclipse. Negative while sunlit, counting down to the next '
                        'eclipse entry.'),
    },
    'timeSinceEclipse': {
        'description': ('Seconds since eclipse exit while the spacecraft is '
                        'sunlit. Negative during eclipse, counting down to '
                        'eclipse exit.'),
    },
}


def _decode(value) -> str:
    if isinstance(value, bytes):
        return value.decode('utf-8')
    if isinstance(value, np.ndarray):
        if value.shape == ():
            return _decode(value.item())
        if value.size == 1:
            return _decode(value.reshape(-1)[0])
    if isinstance(value, str):
        return value
    return str(value)


def _attr_str(group, name) -> str | None:
    if name not in group.attrs:
        return None
    return _decode(group.attrs[name])


class Granule:
    """One L1B HDF5 file, with V1 root names and V2 group names resolved."""

    def __init__(self, path) -> None:
        self.path = path
        self.file = h5py.File(path, 'r')
        try:
            self._open()
        except Exception:
            self.file.close()
            raise

    def _open(self) -> None:
        path = self.path
        self.kind, self.sat_id, self.sat_sub, self.inst_id, self.norad = detect(self.file)
        self.version = product_version(self.file)
        if self.version not in SUPPORTED_VERSIONS[self.kind]:
            raise ValueError(
                f'{path} is {self.kind} product version {self.version}, which this converter '
                f'does not support. Supported versions: {", ".join(SUPPORTED_VERSIONS[self.kind])}.')
        self.nscans = int(self.dataset('scans').shape[0])
        self.nspots = int(self.dataset('spots').shape[0])
        self.nchans = int(self.dataset('channels').shape[0])
        self.nlocs = self.nscans * self.nspots
        self.tropics = self.kind == TROPICS_L1B
        if self.nchans != NCHANNELS:
            raise ValueError(
                f'{path} has {self.nchans} channels; this converter writes {NCHANNELS}.')

    def close(self) -> None:
        self.file.close()

    def has(self, name) -> bool:
        return self._lookup(name) is not None

    def dataset(self, name) -> h5py.Dataset:
        found = self._lookup(name)
        if found is None:
            raise KeyError(f'{self.path} is missing variable {name}')
        return found

    def _lookup(self, name) -> h5py.Dataset | None:
        obj = self.file.get(name)
        if isinstance(obj, h5py.Dataset):
            return obj
        for group_name in V2_GROUPS:
            group = self.file.get(group_name)
            if isinstance(group, h5py.Group):
                child = group.get(name)
                if isinstance(child, h5py.Dataset):
                    return child
        return None

    def read(self, name, dtype, fill) -> np.ndarray:
        """Read a dataset, mapping its fill, NaNs, and valid_range onto fill."""
        ds = self.dataset(name)
        raw = np.array(ds)
        mask = np.zeros(raw.shape, dtype=bool)
        if '_FillValue' in ds.attrs:
            src_fill = np.array(ds.attrs['_FillValue']).reshape(-1)[0]
            mask |= raw == raw.dtype.type(src_fill)
        if np.issubdtype(raw.dtype, np.floating):
            mask |= ~np.isfinite(raw)
        if 'valid_range' in ds.attrs:
            bounds = np.array(ds.attrs['valid_range']).reshape(-1)
            if bounds.dtype.kind not in 'SUO' and bounds.size == 2:
                mask |= (raw < bounds[0]) | (raw > bounds[1])
        out = np.array(raw, dtype=dtype, copy=True)
        out[mask] = fill
        return out


def detect(h5) -> tuple[str, int, int, int, str]:
    kind = TIO_L1B
    sat_id = 999
    sat_sub = 999
    inst_id = 999
    norad = ''

    platform = _attr_str(h5, 'platform')
    if platform and platform[:8] == 'Tomorrow':
        sat_id = 769
        inst_id = 536
        sat_sub = 100 + int(platform[10:12])
        norad = 'S' + platform[10:12]
        collection = _attr_str(h5, 'collection')
        if collection is not None:
            if 'L1C' in collection:
                kind = TIO_L1C
            elif 'L1B-TBR' in collection:
                kind = TIO_L1BR
            elif 'L1B-TB' in collection:
                kind = TIO_L1B
            else:
                raise ValueError('Malformed TMS file. Missing product type.')
        elif _attr_str(h5, 'L1C_SW_Ver') is not None or 'L1C_SW_Ver' in h5.attrs:
            kind = TIO_L1C
        elif 'L1BR_SW_Ver' in h5.attrs:
            kind = TIO_L1BR
        elif 'L1b_SW_Ver' in h5.attrs:
            kind = TIO_L1B
        else:
            raise ValueError('Malformed TMS file. Missing product type.')
        return kind, sat_id, sat_sub, inst_id, norad

    source = _attr_str(h5, 'Source')
    if source and source[:7] == 'TROPICS':
        kind = TROPICS_L1B
        inst_id = 433
        sat_id = TROPICS_IDS.get(source, 999)
        return kind, sat_id, sat_sub, inst_id, source

    raise ValueError('Input file is not a TROPICS or TMS L1B data file.')


def product_version(h5) -> str | None:
    """Product version as 'VMM-mm'. Files older than V00-07 only carry a software version."""
    version = _attr_str(h5, 'version')
    if version:
        return version.strip()
    for name in ('L1b_SW_Ver', 'L1BR_SW_Ver', 'L1C_SW_Ver'):
        software = _attr_str(h5, name)
        if not software:
            continue
        parts = software.strip().split('.')
        if len(parts) >= 2 and parts[0].isdigit() and parts[1].isdigit():
            return f'V{int(parts[0]):02d}-{int(parts[1]):02d}'
    return None


def has_observations(path) -> bool:
    """Placeholder granules covering data gaps have the group skeleton but no dimensions."""
    with h5py.File(path, 'r') as h5:
        scans = h5.get('scans')
        spots = h5.get('spots')
        if not isinstance(scans, h5py.Dataset) or not isinstance(spots, h5py.Dataset):
            return False
        return scans.size > 0 and spots.size > 0


def _field(nlocs, rank, dtype, fill) -> np.ndarray:
    shape = (nlocs, NCHANNELS) if rank == 2 else (nlocs,)
    return np.full(shape, fill, dtype=dtype)


def declare_fields(kind, nlocs) -> dict[str, dict]:
    """Allocate every variable the C++ writer creates, initially at fill."""
    fields = {}

    def add(group, name, rank, dtype, fill, **attrs) -> None:
        for key, value in VARIABLE_ATTRS.get(name, {}).items():
            attrs.setdefault(key, value)
        unit = UNITS.get(name)
        if unit and 'units' not in attrs:
            attrs['units'] = unit
        fields[f'{group}/{name}'] = {
            'data': _field(nlocs, rank, dtype, fill),
            'fill': fill,
            'dims': ['Location', 'Channel'] if rank == 2 else ['Location'],
            'attrs': attrs,
        }

    add('MetaData', 'dateTime', 1, np.int64, TIME_FILL)
    for name in ('latitude', 'longitude', 'sensorAzimuthAngle', 'sensorViewAngle',
                 'sensorZenithAngle'):
        add('MetaData', name, 1, np.float32, FLOAT_FILL)
    for name in ('satelliteAscendingFlag', 'dayOrNightQualifier', 'spacecraftManeuverFlag',
                 'nonOceanFlag', 'payloadOrientationFlag'):
        add('MetaData', name, 1, np.int32, UINT_FILL)
    add('MetaData', 'coldCalibrationFlag', 2, np.int32, UINT_FILL)
    add('ObsValue', 'brightnessTemperature', 2, np.float32, FLOAT_FILL)
    add('ObsError', 'brightnessTemperature', 2, np.float32, FLOAT_FILL)
    for name in ('satelliteIdentifier', 'satelliteSubIdentifier', 'instrumentIdentifier',
                 'sensorScanPosition'):
        add('MetaData', name, 1, np.int32, ID_FILL)

    for name in ('solarAzimuthAngle', 'solarZenithAngle', 'lunarAzimuthAngle',
                 'lunarZenithAngle', 'timeSinceLastTerminatorCrossing',
                 'timeToNextTerminatorCrossing', 'timeSinceNightToDayTerminatorCrossing'):
        add('MetaData', name, 1, np.float32, FLOAT_FILL)

    if kind == TROPICS_L1B:
        for name in ('nonOceanFlag_legacy', 'intrusionFlag', 'hotCalibrationFlag',
                     'compositePreQCFlag'):
            add('MetaData', name, 2, np.int32, UINT_FILL)
        return fields

    if kind == TIO_L1B:
        add('MetaData', 'multiMask', 1, np.int32, UINT_FILL)

    for name, rank in (
        ('cloudClearFraction', 2), ('landAreaFraction', 2), ('solarBetaAngle', 1),
        ('attitudeErrorDeg', 1), ('NEDT_DS', 2), ('NEDT_ICT', 2), ('NEDT_ND', 2),
        ('numberOfGPSSats', 1), ('antennaTemperature_ICT', 2), ('ICT_emissivity', 2),
        ('elevation', 2), ('snowDepth', 2), ('snowIceFraction', 2),
        ('instrumentTemperature_WF_RFE', 1), ('instrumentTemperature_G_RFE', 1),
        ('instrumentTemperature_ICT1', 1), ('instrumentTemperature_ICT2', 1),
        ('instrumentTemperature_ICT3', 1), ('instrumentTemperature_ICT4', 1),
        ('sensorLatitude', 1), ('sensorLongitude', 1), ('orbitAngle', 1),
        ('nadirPointingAngle', 1), ('spacecraftYawAngle', 1),
        ('spacecraftPitchAngle', 1), ('spacecraftRollAngle', 1),
    ):
        add('MetaData', name, rank, np.float32, FLOAT_FILL)
    add('MetaData', 'timeInEclipse', 1, np.float32, ECLIPSE_FILL)
    add('MetaData', 'timeSinceEclipse', 1, np.float32, ECLIPSE_FILL)
    for name, rank in (
        ('ICTCalibrationFlag', 2), ('lunarIntrusionFlag', 2), ('NDCalibrationFlag', 2),
        ('solarIntrusionFlag', 2), ('starTrackerStatus', 1), ('ICT_ND_ConsistencyFlag', 2),
        ('outlierTimestampFlag', 1), ('RFI_Flag', 2), ('SDRTX_Flag', 1),
        ('attitudeInvalidFlag', 1), ('anomalousScanPeriodFlag', 1), ('ASICStatusFlag', 1),
        ('numberOfMissingSpots_ADC', 1), ('numberOfMissingSpots_ASIC', 1),
        ('noiseDiodeStatus_ADC', 1), ('noiseDiodeStatus_ASIC', 1),
    ):
        add('MetaData', name, rank, np.int32, UINT_FILL)
    add('MetaData', 'combinedQualityFlag', 2, np.int32, INT_FILL)
    for rx in ('ADC', 'ASIC'):
        add('MetaData', f'attitudeErrorDeg_{rx}', 1, np.float32, FLOAT_FILL)
        add('MetaData', f'numberOfGPSSats_{rx}', 1, np.float32, FLOAT_FILL)
        add('MetaData', f'starTrackerStatus_{rx}', 1, np.int32, UINT_FILL)
        add('MetaData', f'outlierTimestampFlag_{rx}', 1, np.int32, UINT_FILL)
        add('MetaData', f'SDRTX_Flag_{rx}', 1, np.int32, UINT_FILL)
    return fields


def _put(fields, name, values, offset) -> None:
    dest = fields[name]['data']
    count = values.shape[0]
    dest[offset:offset + count] = values


def _channel0(values, tropics) -> np.ndarray:
    if values.ndim < 3:
        return values.reshape(-1)
    if tropics:
        return values[0].reshape(-1)
    return values[:, :, 0].reshape(-1)


def _as_loc_chan(values, tropics) -> np.ndarray:
    if tropics:
        if values.ndim != 3:
            raise ValueError(f'Expected a channel-first cube, got shape {values.shape}')
        nch, nscan, nspot = values.shape
        out = np.empty((nscan * nspot, nch), dtype=values.dtype)
        for ich in range(nch):
            out[:, ich] = values[ich].reshape(-1)
        return out
    if values.ndim == 3:
        return values.reshape(-1, values.shape[-1])
    raise ValueError(f'Expected spots x scans x channels, got shape {values.shape}')


def _broadcast_scan(line, nspots) -> np.ndarray:
    """Repeat one value per scan across spots. Location index is spot * nscans + scan."""
    return np.broadcast_to(np.asarray(line), (nspots, line.shape[0])).reshape(-1)


def _range_fill(line, vmin, vmax, fill) -> np.ndarray:
    vals = np.array(line, dtype=np.float32, copy=True)
    bad = ~np.isfinite(vals) | (vals < vmin) | (vals > vmax)
    vals[bad] = fill
    return vals


def _expand_scan_channel(scan_ch, nspots) -> np.ndarray:
    return np.broadcast_to(scan_ch, (nspots,) + tuple(scan_ch.shape)).reshape(
        nspots * scan_ch.shape[0], scan_ch.shape[1])


def convert_datetime(granule) -> tuple[list[datetime], np.ndarray]:
    year = granule.read('Year', np.int32, -1)
    month = granule.read('Month', np.int32, -1)
    day = granule.read('Day', np.int32, -1)
    hour = granule.read('Hour', np.int32, -1)
    minute = granule.read('Minute', np.int32, -1)
    second = granule.read('Second', np.int32, -1)
    stamps = []
    for i in range(granule.nscans):
        stamps.append(datetime(
            int(year[i]), int(month[i]), int(day[i]),
            int(hour[i]), int(minute[i]), int(second[i]),
            tzinfo=timezone.utc))
    seconds = np.empty(granule.nlocs, dtype=np.int64)
    epoch = datetime(1970, 1, 1, tzinfo=timezone.utc)
    for scan, stamp in enumerate(stamps):
        sec = int((stamp - epoch).total_seconds())
        for spot in range(granule.nspots):
            if granule.tropics:
                index = scan * granule.nspots + spot
            else:
                index = spot * granule.nscans + scan
            seconds[index] = sec
    return stamps, seconds


def _copy_line(granule, fields, src, dest, offset, vmin, vmax, fill, column=0) -> None:
    raw = granule.read(src, np.float64, np.nan)
    if raw.ndim == 1:
        line = raw
    else:
        line = raw[:, column]
    values = _broadcast_scan(_range_fill(line, vmin, vmax, fill), granule.nspots)
    _put(fields, dest, values, offset)


def _angles(granule, fields, offset) -> None:
    for src, dest in (
        ('solar_azimuth_angle', 'MetaData/solarAzimuthAngle'),
        ('solar_zenith_angle', 'MetaData/solarZenithAngle'),
        ('lunar_azimuth_angle', 'MetaData/lunarAzimuthAngle'),
        ('lunar_zenith_angle', 'MetaData/lunarZenithAngle'),
    ):
        if granule.has(src):
            values = granule.read(src, np.float32, FLOAT_FILL)
            _put(fields, dest, _channel0(values, granule.tropics), offset)


def _cal_flag(granule, name) -> np.ndarray:
    raw = granule.read(name, np.int32, UINT_FILL)
    if raw.ndim == 2:
        cube = raw[np.newaxis, ...]
    elif raw.ndim == 3:
        cube = raw
    else:
        raise ValueError(f'{name} has an unexpected rank {raw.ndim}')
    any_set = np.any(cube == 1, axis=0)
    any_clear = np.any(cube == 0, axis=0)
    out = np.full(cube.shape[1:], UINT_FILL, dtype=np.int32)
    out[any_clear] = 0
    out[any_set] = 1
    return out


def _scan_channel_float(granule, name, vmin, vmax, fill) -> np.ndarray:
    raw = granule.read(name, np.float64, np.nan)
    if raw.ndim == 2:
        return _range_fill(raw, vmin, vmax, fill)
    if raw.ndim != 3:
        raise ValueError(f'{name} has an unexpected rank {raw.ndim}')
    good = np.isfinite(raw) & (raw >= vmin) & (raw <= vmax)
    total = np.where(good, raw, 0.0).sum(axis=0)
    count = good.sum(axis=0)
    out = np.full(raw.shape[1:], fill, dtype=np.float32)
    np.divide(total, count, out=out, where=count > 0)
    return out


def _sensor_line(granule, name, sensor, nspots, vmin, vmax, fill) -> np.ndarray:
    raw = granule.read(name, np.float64, np.nan)
    if sensor >= raw.shape[0]:
        raise ValueError(f'{name} does not have sensor {sensor}')
    return _broadcast_scan(_range_fill(raw[sensor], vmin, vmax, fill), nspots)


def _receiver_column(granule, name, receiver, valid_max) -> np.ndarray | None:
    if not granule.has(name):
        return None
    raw = granule.read(name, np.int32, UINT_FILL)
    column = raw[:, receiver]
    scans = np.full(column.shape, UINT_FILL, dtype=np.int32)
    ok = column <= valid_max
    scans[ok] = column[ok]
    return _broadcast_scan(scans, granule.nspots)


def _scan_flag(granule, name) -> np.ndarray | None:
    if not granule.has(name):
        return None
    scans = granule.read(name, np.int32, UINT_FILL).reshape(-1)
    vals = np.full(scans.shape, UINT_FILL, dtype=np.int32)
    ok = scans <= 1
    vals[ok] = scans[ok]
    return _broadcast_scan(vals, granule.nspots)


def _per_receiver(granule, name, dtype, fill) -> tuple[np.ndarray, np.ndarray | None] | None:
    if not granule.has(name):
        return None
    values = granule.read(name, dtype, fill)
    if values.ndim == 3:
        adc = values[:, :, 0].reshape(-1)
        asic = values[:, :, 1].reshape(-1)
        return adc, asic
    flat = values.reshape(-1)
    return flat, None


def derive_tbr_flags(granule, fields, offset) -> None:
    needed = (
        'brightness_temperature', 'flagSDRTX', 'flagOutlierTimestamp', 'StarTrackerStatus',
        'AttitudeErrorDeg', 'flagNonOcean', 'flagICT_ND_Consistency', 'flagICTCal',
        'flagNDCal', 'flagColdCal', 'flagPLOrientation', 'flagDayNight', 'flagAscDesc',
        'flagManeuver', 'flagSolarIntrusion', 'flagLunarIntrusion')
    if any(not granule.has(name) for name in needed):
        return
    if granule.dataset('flagSDRTX').ndim != 3:
        return
    if granule.nchans < 4:
        raise ValueError('Expected at least 4 channels.')

    # Raw values. A fill byte is nonzero, and the TBR rules treat that as flagged.
    def raw(name, dtype) -> np.ndarray:
        return np.array(granule.dataset(name), dtype=dtype, copy=True)

    tb = raw('brightness_temperature', np.float32).reshape(granule.nlocs, granule.nchans)
    sdrtx = raw('flagSDRTX', np.int32).reshape(granule.nlocs, 2)
    outlier = raw('flagOutlierTimestamp', np.int32).reshape(granule.nlocs, 2)
    star = raw('StarTrackerStatus', np.int32).reshape(granule.nlocs, 2)
    att = raw('AttitudeErrorDeg', np.float32).reshape(granule.nlocs, 2)
    non_ocean = raw('flagNonOcean', np.int32).reshape(granule.nlocs, granule.nchans)

    def cal_or(name) -> np.ndarray:
        raw = np.array(granule.dataset(name)).astype(np.uint8, copy=False)
        flat = raw.reshape(-1)
        block = granule.nscans * granule.nchans
        if flat.size == 0 or flat.size % block != 0:
            raise ValueError(f'{name} has unexpected dimensions.')
        folded = np.zeros(block, dtype=np.uint8)
        np.bitwise_or.at(folded, np.arange(flat.size) % block, (flat != 0).astype(np.uint8))
        return folded.reshape(granule.nscans, granule.nchans)

    ict = cal_or('flagICTCal')
    ndc = cal_or('flagNDCal')
    cold = cal_or('flagColdCal')
    bit_sources = (
        (4, raw('flagICT_ND_Consistency', np.int32).reshape(granule.nlocs, granule.nchans)),
        (9, raw('flagPLOrientation', np.int32).reshape(granule.nlocs, granule.nchans)),
        (10, raw('flagDayNight', np.int32).reshape(granule.nlocs, granule.nchans)),
        (11, raw('flagAscDesc', np.int32).reshape(granule.nlocs, granule.nchans)),
        (12, raw('flagManeuver', np.int32).reshape(granule.nlocs, granule.nchans)),
        (13, raw('flagSolarIntrusion', np.int32).reshape(granule.nlocs, granule.nchans)),
        (14, raw('flagLunarIntrusion', np.int32).reshape(granule.nlocs, granule.nchans)),
    )

    sdrtx_scan = np.zeros(granule.nscans, dtype=bool)
    for loc in range(granule.nlocs):
        if sdrtx[loc, 0] != 0:
            sdrtx_scan[loc % granule.nscans] = True

    def valid_tb(temp) -> np.ndarray:
        return np.isfinite(temp) & (temp > 0)

    ch3 = (valid_tb(tb[:, 1]) & valid_tb(tb[:, 2]) & valid_tb(tb[:, 3])
           & (tb[:, 2] > (tb[:, 1] + tb[:, 3]) / 2 + 10))
    rfi = np.zeros((granule.nlocs, granule.nchans), dtype=np.int32)
    combined = np.zeros((granule.nlocs, granule.nchans), dtype=np.int32)
    per_loc = ((np.int32(1) << 2) * ((outlier[:, 0] != 0) | (outlier[:, 1] != 0)).astype(np.int32)
               + (np.int32(1) << 5) * (
                   (star[:, 0] != 0) | (star[:, 1] != 0)
                   | (att[:, 0] > 0.75) | (att[:, 1] > 0.75)).astype(np.int32))
    for loc in range(granule.nlocs):
        scan = loc % granule.nscans
        for ch in range(granule.nchans):
            flagged = bool(sdrtx_scan[scan] or (ch == 2 and ch3[loc]))
            rfi[loc, ch] = np.int32(flagged)
            flags = per_loc[loc]
            flags |= (np.int32(1) << 1) if non_ocean[loc, ch] == 1 else 0
            flags |= (np.int32(1) << 3) if flagged else 0
            flags |= (np.int32(1) << 6) if ict[scan, ch] else 0
            flags |= (np.int32(1) << 7) if ndc[scan, ch] else 0
            flags |= (np.int32(1) << 8) if cold[scan, ch] else 0
            for bit, values in bit_sources:
                if values[loc, ch] != 0:
                    flags |= np.int32(1) << bit
            combined[loc, ch] = flags
    _put(fields, 'MetaData/RFI_Flag', rfi, offset)
    _put(fields, 'MetaData/combinedQualityFlag', combined, offset)


def convert_tio(granule, fields, offset) -> None:
    if granule.kind == TIO_L1B and granule.has('MultiMask'):
        mask = granule.read('MultiMask', np.int32, UINT_FILL).reshape(-1)
        _put(fields, 'MetaData/multiMask', mask, offset)

    beta = granule.read('solar_beta_angle', np.float32, FLOAT_FILL).reshape(-1)
    _put(fields, 'MetaData/solarBetaAngle',
         _broadcast_scan(_range_fill(beta, -90, 90, FLOAT_FILL), granule.nspots), offset)

    scan_pos = np.empty(granule.nlocs, dtype=np.int32)
    for i in range(granule.nlocs):
        scan_pos[i] = (i // granule.nscans) + 1
    _put(fields, 'MetaData/sensorScanPosition', scan_pos, offset)

    clear = granule.read('clear_fraction', np.float32, FLOAT_FILL)
    _put(fields, 'MetaData/cloudClearFraction', clear.reshape(granule.nlocs, granule.nchans), offset)

    for src, dest in (
        ('flagICTCal', 'MetaData/ICTCalibrationFlag'),
        ('flagNDCal', 'MetaData/NDCalibrationFlag'),
        ('flagColdCal', 'MetaData/coldCalibrationFlag'),
    ):
        reduced = _cal_flag(granule, src)
        _put(fields, dest, _expand_scan_channel(reduced, granule.nspots), offset)

    for src, dest in (
        ('flagLunarIntrusion', 'MetaData/lunarIntrusionFlag'),
        ('flagSolarIntrusion', 'MetaData/solarIntrusionFlag'),
        ('land_fraction', 'MetaData/landAreaFraction'),
    ):
        values = granule.read(src, fields[dest]['data'].dtype, fields[dest]['fill'])
        _put(fields, dest, values.reshape(granule.nlocs, granule.nchans), offset)

    for src, dest in (
        ('flagAscDesc', 'MetaData/satelliteAscendingFlag'),
        ('flagDayNight', 'MetaData/dayOrNightQualifier'),
        ('flagManeuver', 'MetaData/spacecraftManeuverFlag'),
        ('flagPLOrientation', 'MetaData/payloadOrientationFlag'),
    ):
        values = granule.read(src, np.int32, UINT_FILL)
        _put(fields, dest, _channel0(values, False), offset)
    if granule.has('flagNonOcean'):
        values = granule.read('flagNonOcean', np.int32, UINT_FILL)
        _put(fields, 'MetaData/nonOceanFlag', _channel0(values, False), offset)

    for src, dest, dtype, fill in (
        ('AttitudeErrorDeg', 'MetaData/attitudeErrorDeg', np.float32, FLOAT_FILL),
        ('NumGPSSats', 'MetaData/numberOfGPSSats', np.float32, FLOAT_FILL),
        ('StarTrackerStatus', 'MetaData/starTrackerStatus', np.int32, UINT_FILL),
        ('flagOutlierTimestamp', 'MetaData/outlierTimestampFlag', np.int32, UINT_FILL),
        ('flagSDRTX', 'MetaData/SDRTX_Flag', np.int32, UINT_FILL),
    ):
        planes = _per_receiver(granule, src, dtype, fill)
        if planes is None:
            continue
        adc, asic = planes
        _put(fields, dest, adc, offset)
        _put(fields, dest + '_ADC', adc, offset)
        if asic is not None:
            _put(fields, dest + '_ASIC', asic, offset)

    for src, dest, vmin, vmax in (
        ('NEDT_DS', 'MetaData/NEDT_DS', 0, 100),
        ('NEDT_ICT', 'MetaData/NEDT_ICT', 0, 100),
        ('NEDT_ND', 'MetaData/NEDT_ND', 0, 100),
        ('Ta_ICT', 'MetaData/antennaTemperature_ICT', 0, 400),
        ('ICT_emissivity', 'MetaData/ICT_emissivity', 0, 1),
    ):
        if granule.has(src):
            reduced = _scan_channel_float(granule, src, vmin, vmax, FLOAT_FILL)
            _put(fields, dest, _expand_scan_channel(reduced, granule.nspots), offset)

    if granule.has('elevation'):
        values = granule.read('elevation', np.float32, FLOAT_FILL)
        _put(fields, 'MetaData/elevation', values.reshape(granule.nlocs, granule.nchans), offset)
    if granule.has('flagICT_ND_Consistency'):
        values = granule.read('flagICT_ND_Consistency', np.int32, UINT_FILL)
        _put(fields, 'MetaData/ICT_ND_ConsistencyFlag',
             values.reshape(granule.nlocs, granule.nchans), offset)
    if granule.has('flagRFI'):
        values = granule.read('flagRFI', np.int32, UINT_FILL)
        _put(fields, 'MetaData/RFI_Flag', values.reshape(granule.nlocs, granule.nchans), offset)
    if granule.has('combinedQualityFlag'):
        values = granule.read('combinedQualityFlag', np.int32, INT_FILL)
        _put(fields, 'MetaData/combinedQualityFlag',
             values.reshape(granule.nlocs, granule.nchans), offset)
    if (granule.kind == TIO_L1B and not granule.has('flagRFI')
            and not granule.has('combinedQualityFlag')):
        derive_tbr_flags(granule, fields, offset)

    if granule.has('instrTemp'):
        nsens = granule.dataset('instrTemp').shape[0]
        _put(fields, 'MetaData/instrumentTemperature_WF_RFE',
             _sensor_line(granule, 'instrTemp', 0, granule.nspots, -50, 50, FLOAT_FILL), offset)
        _put(fields, 'MetaData/instrumentTemperature_G_RFE',
             _sensor_line(granule, 'instrTemp', 1, granule.nspots, -50, 50, FLOAT_FILL), offset)
        if nsens >= 6:
            for sensor, dest in enumerate((
                'MetaData/instrumentTemperature_ICT1',
                'MetaData/instrumentTemperature_ICT2',
                'MetaData/instrumentTemperature_ICT3',
                'MetaData/instrumentTemperature_ICT4',
            ), start=2):
                _put(fields, dest,
                     _sensor_line(granule, 'instrTemp', sensor, granule.nspots, -50, 50, FLOAT_FILL),
                     offset)
    if granule.has('temp_ICT'):
        for sensor, dest in enumerate((
            'MetaData/instrumentTemperature_ICT1',
            'MetaData/instrumentTemperature_ICT2',
            'MetaData/instrumentTemperature_ICT3',
            'MetaData/instrumentTemperature_ICT4',
        )):
            _put(fields, dest,
                 _sensor_line(granule, 'temp_ICT', sensor, granule.nspots, -50, 50, FLOAT_FILL),
                 offset)

    for src, dest in (('snowDepth', 'MetaData/snowDepth'),
                      ('snowIceFraction', 'MetaData/snowIceFraction')):
        if granule.has(src):
            values = granule.read(src, np.float32, FLOAT_FILL)
            _put(fields, dest, values.reshape(granule.nlocs, granule.nchans), offset)

    for src, dest in (
        ('flagAttitudeInvalid', 'MetaData/attitudeInvalidFlag'),
        ('flagAnomalousScanPeriod', 'MetaData/anomalousScanPeriodFlag'),
        ('flagASICStatus', 'MetaData/ASICStatusFlag'),
    ):
        values = _scan_flag(granule, src)
        if values is not None:
            _put(fields, dest, values, offset)

    for src, receiver, dest, valid_max in (
        ('numMissingSpots', 0, 'MetaData/numberOfMissingSpots_ADC', 240),
        ('numMissingSpots', 1, 'MetaData/numberOfMissingSpots_ASIC', 240),
        ('flagNDStatus', 0, 'MetaData/noiseDiodeStatus_ADC', 1),
        ('flagNDStatus', 1, 'MetaData/noiseDiodeStatus_ASIC', 1),
    ):
        values = _receiver_column(granule, src, receiver, valid_max)
        if values is not None:
            _put(fields, dest, values, offset)

    tb_name = ('brightness_temperature_xcal' if granule.kind == TIO_L1C
               else 'brightness_temperature')
    tb = granule.read(tb_name, np.float32, FLOAT_FILL)
    _put(fields, 'ObsValue/brightnessTemperature',
         tb.reshape(granule.nlocs, granule.nchans), offset)


def _expand_cal_quality(granule, fields, offset) -> None:
    raw = granule.read('calQualityFlag', np.int32, 0)
    # Source is channels x scans x spots. A set bit becomes 1 on that channel.
    bit_map = (
        (1 << 0, 'MetaData/nonOceanFlag_legacy'),
        (1 << 1, 'MetaData/intrusionFlag'),
        (1 << 2, 'MetaData/spacecraftManeuverFlag'),
        (1 << 3, 'MetaData/coldCalibrationFlag'),
        (1 << 4, 'MetaData/hotCalibrationFlag'),
        (1 << 5, 'MetaData/satelliteAscendingFlag'),
        (1 << 6, 'MetaData/dayOrNightQualifier'),
        (1 << 7, 'MetaData/payloadOrientationFlag'),
        ((1 << 1) | (1 << 2) | (1 << 3) | (1 << 4), 'MetaData/compositePreQCFlag'),
    )
    nch = raw.shape[0]
    for mask, dest in bit_map:
        plane = ((raw & mask) > 0).astype(np.int32)
        if fields[dest]['data'].ndim == 1:
            # Ascending, day/night, maneuver, and payload flags are per location.
            # The packed flag is still stored per channel; channel 0 is not special
            # here. Each channel is written in turn, matching the C++ hyperslab,
            # so the last channel remains. That is not what we want for Location
            # variables. Those four names are also written below from the same
            # bits, one channel at a time into a Location x Channel variable when
            # the destination is rank 2. Rank-1 destinations keep channel 0.
            _put(fields, dest, plane[0].reshape(-1), offset)
        else:
            out = np.empty((plane.shape[1] * plane.shape[2], nch), dtype=np.int32)
            for ich in range(nch):
                out[:, ich] = plane[ich].reshape(-1)
            _put(fields, dest, out, offset)


def convert_tropics(granule, fields, offset) -> None:
    _expand_cal_quality(granule, fields, offset)
    if granule.has('NonOceanFlag'):
        values = granule.read('NonOceanFlag', np.int32, UINT_FILL).reshape(-1)
        _put(fields, 'MetaData/nonOceanFlag', values, offset)
    tb = granule.read('brightness_temperature', np.float32, FLOAT_FILL)
    _put(fields, 'ObsValue/brightnessTemperature', _as_loc_chan(tb, True), offset)
    scan_pos = np.empty(granule.nlocs, dtype=np.int32)
    for i in range(granule.nlocs):
        scan_pos[i] = (i % granule.nspots) + 1
    _put(fields, 'MetaData/sensorScanPosition', scan_pos, offset)


def _ms(later, earlier) -> int:
    return int(round((later - earlier).total_seconds() * 1000))


def _terminator_from_tles(norad, start, end, tle_dir) -> tuple[list[datetime], list[int]]:
    from skyfield.api import Loader
    from skyfield.iokit import parse_tle_file
    from skyfield.searchlib import find_discrete

    load = Loader(tle_dir or '.')
    timescale = load.timescale()
    ephemeris = load('de421.bsp')
    t0 = timescale.utc(start.year, start.month, start.day, start.hour, start.minute, start.second)
    t1 = timescale.utc(end.year, end.month, end.day, end.hour, end.minute, end.second)
    with load.open(f'{norad}.tle') as handle:
        elements = list(parse_tle_file(handle, timescale))
    closest = min(elements, key=lambda item: abs(item.epoch - t0))
    if abs(closest.epoch - t0) > 21:
        raise RuntimeError(
            f'TLE file for {norad} ({tle_dir}/{norad}.tle) needs updates. '
            f'Looking for data at {t0} and the closest epoch is {closest.epoch}.')

    def sunlit(time) -> bool:
        return closest.at(time).is_sunlit(ephemeris)

    sunlit.step_days = 1 / (24 * 60 * 60)
    times, values = find_discrete(t0, t1, sunlit)
    stamps = [item.utc_datetime().replace(tzinfo=timezone.utc) for item in times]
    # Skyfield reports 1 when sunlit. Day is 0 and night is 1.
    is_night = [0 if int(value) else 1 for value in values]
    return stamps, is_night


def _apply_crossings(scan_times, crossings, is_night) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
    elapsed = np.full(len(scan_times), -999, dtype=np.float32)
    to_next = np.full(len(scan_times), -999, dtype=np.float32)
    since = np.full(len(scan_times), -999, dtype=np.float32)
    if len(crossings) <= 1:
        return elapsed, to_next, since
    if not (crossings[0] < scan_times[0] < crossings[-1]):
        return elapsed, to_next, since
    dur_first = _ms(scan_times[0], crossings[0])
    current = 0
    for index, stamp in enumerate(crossings):
        delta = _ms(scan_times[0], stamp)
        if 0 <= delta < dur_first:
            dur_first = delta
            current = index
    nxt = current + 1
    for index, stamp in enumerate(scan_times):
        if stamp > crossings[-1]:
            print(f'WARNING: stopping terminator crossing search at scanline {index} '
                  f'of {len(scan_times)} because it is beyond the last available '
                  'terminator crossing.')
            break
        while _ms(crossings[nxt], stamp) < 0:
            current += 1
            nxt += 1
            if nxt >= len(crossings):
                raise RuntimeError('Bad scanline advance. Could not find another terminator crossing.')
        elapsed[index] = _ms(stamp, crossings[current]) / 1000.0
        to_next[index] = _ms(crossings[nxt], stamp) / 1000.0
        if is_night[current] == 0:
            since[index] = elapsed[index] / 3600.0
        elif is_night[current] == 1:
            since[index] = -to_next[index] / 3600.0
        else:
            raise RuntimeError(f'Bad day/night flag. Expected 0 or 1, got {is_night[current]}')
    return elapsed, to_next, since


def convert_granule(granule, fields, offset, use_tles, tle_dir) -> None:
    for src, dest in (
        ('latitude', 'MetaData/latitude'),
        ('longitude', 'MetaData/longitude'),
        ('sensor_azimuth_angle', 'MetaData/sensorAzimuthAngle'),
        ('sensor_view_angle', 'MetaData/sensorViewAngle'),
        ('sensor_zenith_angle', 'MetaData/sensorZenithAngle'),
    ):
        if granule.has(src):
            values = granule.read(src, np.float32, FLOAT_FILL)
            _put(fields, dest, _channel0(values, granule.tropics), offset)

    for src, dest, vmin, vmax, fill, column in (
        ('scLatitude', 'MetaData/sensorLatitude', -90, 90, -999, 0),
        ('scLongitude', 'MetaData/sensorLongitude', -180, 180, -999, 0),
        ('orbitAngle_deg', 'MetaData/orbitAngle', -180, 180, -999, 0),
        ('nadirAngle_deg', 'MetaData/nadirPointingAngle', 0, 180, -999, 0),
    ):
        if granule.has(src):
            _copy_line(granule, fields, src, dest, offset, vmin, vmax, fill, column)
    if granule.has('YawPitchRoll_deg'):
        _copy_line(granule, fields, 'YawPitchRoll_deg', 'MetaData/spacecraftYawAngle',
                   offset, -180, 400, -999, 0)
        _copy_line(granule, fields, 'YawPitchRoll_deg', 'MetaData/spacecraftPitchAngle',
                   offset, -180, 400, -999, 1)
        _copy_line(granule, fields, 'YawPitchRoll_deg', 'MetaData/spacecraftRollAngle',
                   offset, -180, 400, -999, 2)

    stamps, seconds = convert_datetime(granule)
    _put(fields, 'MetaData/dateTime', seconds, offset)

    have_eclipse = granule.has('timeInEclipse_sec') and granule.has('timeSinceEclipse_sec')
    if have_eclipse:
        def eclipse_line(name) -> np.ndarray:
            line = granule.read(name, np.float64, np.nan).reshape(-1)
            line = line.copy()
            line[np.abs(line) >= 9999] = np.nan
            return line

        in_eclipse = eclipse_line('timeInEclipse_sec')
        since_eclipse = eclipse_line('timeSinceEclipse_sec')
        elapsed = np.full(granule.nscans, np.nan, dtype=np.float64)
        to_next = np.full(granule.nscans, np.nan, dtype=np.float64)
        since_day = np.full(granule.nscans, np.nan, dtype=np.float64)
        for scan in range(granule.nscans):
            if not np.isfinite(in_eclipse[scan]) or not np.isfinite(since_eclipse[scan]):
                continue
            eclipsed = in_eclipse[scan] >= 0
            elapsed[scan] = in_eclipse[scan] if eclipsed else since_eclipse[scan]
            to_next[scan] = -since_eclipse[scan] if eclipsed else -in_eclipse[scan]
            since_day[scan] = since_eclipse[scan] / 3600.0
        _put(fields, 'MetaData/timeInEclipse',
             _broadcast_scan(_range_fill(in_eclipse, -10000, 10000, ECLIPSE_FILL), granule.nspots),
             offset)
        _put(fields, 'MetaData/timeSinceEclipse',
             _broadcast_scan(_range_fill(since_eclipse, -10000, 10000, ECLIPSE_FILL), granule.nspots),
             offset)
        _put(fields, 'MetaData/timeSinceLastTerminatorCrossing',
             _broadcast_scan(_range_fill(elapsed, 0, 604800, FLOAT_FILL), granule.nspots), offset)
        _put(fields, 'MetaData/timeToNextTerminatorCrossing',
             _broadcast_scan(_range_fill(to_next, 0, 604800, FLOAT_FILL), granule.nspots), offset)
        _put(fields, 'MetaData/timeSinceNightToDayTerminatorCrossing',
             _broadcast_scan(_range_fill(since_day, -24, 24, FLOAT_FILL), granule.nspots), offset)
    elif use_tles:
        window_start = stamps[0] - timedelta(hours=48)
        window_end = stamps[-1] + timedelta(hours=48)
        crossings, is_night = _terminator_from_tles(
            granule.norad, window_start, window_end, tle_dir)
        elapsed, to_next, since_day = _apply_crossings(stamps, crossings, is_night)
        _put(fields, 'MetaData/timeSinceLastTerminatorCrossing',
             _broadcast_scan(_range_fill(elapsed, 0, 604800, FLOAT_FILL), granule.nspots), offset)
        _put(fields, 'MetaData/timeToNextTerminatorCrossing',
             _broadcast_scan(_range_fill(to_next, 0, 604800, FLOAT_FILL), granule.nspots), offset)
        _put(fields, 'MetaData/timeSinceNightToDayTerminatorCrossing',
             _broadcast_scan(_range_fill(since_day, -24, 24, FLOAT_FILL), granule.nspots), offset)

    if granule.kind in (TIO_L1B, TROPICS_L1B, TIO_L1BR):
        _angles(granule, fields, offset)
    if granule.kind == TROPICS_L1B:
        convert_tropics(granule, fields, offset)
    else:
        convert_tio(granule, fields, offset)


def _identities(granule, fields) -> None:
    nlocs = fields['MetaData/latitude']['data'].shape[0]
    fields['MetaData/satelliteIdentifier']['data'][:] = granule.sat_id
    fields['MetaData/satelliteSubIdentifier']['data'][:] = granule.sat_sub
    fields['MetaData/instrumentIdentifier']['data'][:] = granule.inst_id
    freq = TROPICS_FREQ_GHZ if granule.tropics else TIO_FREQ_GHZ
    fields['MetaData/sensorChannelNumber'] = {
        'data': np.arange(1, NCHANNELS + 1, dtype=np.int32),
        'fill': ID_FILL,
        'dims': ['Channel'],
        'attrs': {},
    }
    fields['MetaData/sensorCentralFrequency'] = {
        'data': (freq * 1.0e9).astype(np.float32),
        'fill': FLOAT_FILL,
        'dims': ['Channel'],
        'attrs': {'units': 'Hz'},
    }
    if fields['MetaData/satelliteIdentifier']['data'].shape[0] != nlocs:
        raise RuntimeError('Location count changed while writing satellite ids.')


def write_ioda(path, fields, nlocs) -> None:
    from pyioda.ioda_obs_space import ObsSpace

    channels = np.arange(1, NCHANNELS + 1, dtype=np.int32)
    space = ObsSpace(path, mode='w', dim_dict={'Location': int(nlocs), 'Channel': channels})
    for name, spec in fields.items():
        data = np.ascontiguousarray(spec['data'])
        fill = spec['fill']
        if np.issubdtype(data.dtype, np.floating):
            fill = float(fill)
        else:
            fill = int(fill)
        variable = space.create_var(name, dtype=data.dtype, dim_list=spec['dims'], fillval=fill)
        variable.write_data(data)
        for key, value in spec['attrs'].items():
            variable.write_attr(key, value)
    space.write_attr('converter', 'convert_tio_tms.py')


def convert_files(inputs, output, use_tles, tle_dir) -> None:
    kept = []
    for path in inputs:
        if has_observations(path):
            kept.append(path)
        else:
            print(f'Warning: skipping input with no observations: {path}', file=sys.stderr)
    if not kept:
        raise ValueError('None of the input files contain observations.')

    granules = []
    try:
        for path in kept:
            granules.append(Granule(path))
        first = granules[0]
        if not first.norad:
            raise ValueError('Cannot find NORAD ID.')
        for granule in granules[1:]:
            if granule.kind != first.kind:
                raise ValueError('Cannot merge files: mismatch in satellite types.')
            if granule.version != first.version:
                raise ValueError(
                    'Cannot merge files: mismatch in product version '
                    f'({first.path} is {first.version}, {granule.path} is {granule.version}).')
            if granule.sat_id != first.sat_id:
                raise ValueError('Cannot merge files: mismatch in sat id.')
            if granule.sat_sub != first.sat_sub:
                raise ValueError('Cannot merge files: mismatch in sat sub id.')
            if granule.inst_id != first.inst_id:
                raise ValueError('Cannot merge files: mismatch in inst id.')
            if not granule.norad:
                raise ValueError('Cannot find NORAD ID.')
        nlocs = sum(granule.nlocs for granule in granules)
        fields = declare_fields(first.kind, nlocs)
        offset = 0
        for granule in granules:
            convert_granule(granule, fields, offset, use_tles, tle_dir)
            offset += granule.nlocs
        _identities(first, fields)
        write_ioda(output, fields, nlocs)
    finally:
        for granule in granules:
            granule.close()


def skyfield_available() -> bool:
    try:
        import skyfield.api  # noqa: F401
    except ImportError:
        return False
    return True


def _git(*args) -> str | None:
    try:
        result = subprocess.run(
            ['git', '-C', os.path.dirname(os.path.abspath(__file__)), *args],
            capture_output=True, text=True, timeout=10, check=True)
    except (OSError, subprocess.SubprocessError):
        return None
    return result.stdout.strip() or None


def _module_info(name) -> str:
    try:
        module = __import__(name, fromlist=['_'])
    except ImportError as exc:
        return f'not importable ({exc})'
    version = getattr(module, '__version__', None)
    location = os.path.dirname(getattr(module, '__file__', '') or '')
    return f'{version} ({location})' if version else location


def version_text() -> str:
    if BUILD_VERSION.startswith('@'):
        version = _git('describe', '--tags', '--always', '--dirty') or 'unknown'
        git_hash = _git('rev-parse', 'HEAD') or 'unknown'
        git_branch = _git('rev-parse', '--abbrev-ref', 'HEAD') or 'unknown'
        origin = 'source tree'
    else:
        version, git_hash, git_branch = BUILD_VERSION, BUILD_GIT_HASH, BUILD_GIT_REFSPEC
        origin = 'build'
    return '\n'.join((
        'convert_tio_tms.py (pure Python)',
        f'  Version:\t{version} ({origin})',
        f'  Git hash:\t{git_hash}',
        f'  Git branch:\t{git_branch}',
        f'  Is skyfield available:\t{skyfield_available()}',
        f'  Script location:\t{os.path.abspath(__file__)}',
        f'  Python:\t{sys.version.split()[0]} ({sys.executable})',
        f'  numpy:\t{_module_info("numpy")}',
        f'  h5py:\t{_module_info("h5py")}',
        f'  pyioda:\t{_module_info("pyioda.ioda")}',
    ))


class _VersionAction(argparse.Action):
    """argparse's version action reflows text and would drop the line breaks."""

    def __init__(self, option_strings, dest=argparse.SUPPRESS, default=argparse.SUPPRESS,
                 help='Show version and environment information, then exit.') -> None:
        super().__init__(option_strings, dest=dest, default=default, nargs=0, help=help)

    def __call__(self, parser, namespace, values, option_string=None) -> None:
        print(version_text())
        parser.exit()


def main(argv=None) -> int:
    try:
        parser = argparse.ArgumentParser(prog='convert_tio_tms.py')
        parser.add_argument(
            '--input', '-i', type=str, nargs='+', action='extend', required=True,
            help='Input files. Format may be L1B-TB or L1B-TBR, so long as they are all '
                 'the same product, product version, and satellite. Files are concatenated '
                 'in the order given.')
        parser.add_argument('--output', '-o', type=str, required=True, help='Output ioda file.')
        parser.add_argument(
            '--use-tles', action=argparse.BooleanOptionalAction,
            default=skyfield_available(),
            help='Use skyfield to make orbital element predictions.')
        parser.add_argument('--tle-dir', type=str, default=None,
                            help='Directory storing the TLE files. Defaults to the current directory.')
        parser.add_argument('--version', action=_VersionAction)
        args = parser.parse_args(argv)

        if args.use_tles and not skyfield_available():
            raise AssertionError('Skyfield was not found. Cannot use TLE files.')
        if args.tle_dir:
            print(f"TLE dir is manually overridden to be '{args.tle_dir}'.")
        print(f'Converting these input files: {args.input}')
        convert_files(args.input, args.output, args.use_tles, args.tle_dir)
        return 0
    except Exception as exc:
        print(f'An unexpected error occurred: {exc}', file=sys.stderr)
        traceback.print_exc()
        return 1


if __name__ == '__main__':
    sys.exit(main())
