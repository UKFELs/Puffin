# Copyright (c) 2012-2026, University of Strathclyde
# Authors: Lawrence T. Campbell
# License: BSD-3-Clause

"""Tests for per-band integrated power discovery and labelling helpers."""

import os
import sys
import tempfile

import numpy as np

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
import puffin_viz_data as pvd
import puffin_viz_theme as pvt
from fakeDump import Checker


class _FakeDset(object):
    def __init__(self, data, attrs=None):
        self._data = np.asarray(data, dtype=float)
        self.attrs = dict(attrs or {})

    def __getitem__(self, item):
        return self._data[item]


def main():
    ck = Checker()

    # Without per-band datasets, discovery returns empty.
    plain = {'power': _FakeDset([1.0, 2.0]), 'powerSI': _FakeDset([10.0, 20.0])}
    ck.check('no bands -> empty powerSI list',
             len(pvd.band_power_datasets(plain, 'powerSI')), 0, tol=0)
    ck.check('no bands -> empty power list',
             len(pvd.band_power_datasets(plain, 'power')), 0, tol=0)

    # With per-band datasets, sorted ascending by harmonic and reading attrs.
    multi = {
        'power': _FakeDset([1.11, 2.22]),
        'powerSI': _FakeDset([11.1, 22.2]),
        'powerSI_h5': _FakeDset([0.1, 0.2], {'bandHarmonic': 5, 'bandFreq': 5.0}),
        'powerSI_h1': _FakeDset([10.0, 20.0], {'bandHarmonic': 1, 'bandFreq': 1.0}),
        'powerSI_h3': _FakeDset([1.0, 2.0], {'bandHarmonic': 3, 'bandFreq': 3.0}),
        'power_h3': _FakeDset([0.1, 0.2]),
        'power_h1': _FakeDset([1.0, 2.0]),
        'powerSI_extra': _FakeDset([99.0]),
    }
    got_si = pvd.band_power_datasets(multi, 'powerSI')
    want_si = [(1, 1.0, 'powerSI_h1'), (3, 3.0, 'powerSI_h3'), (5, 5.0, 'powerSI_h5')]
    ck.check('powerSI bands match expected list', int(got_si == want_si), 1, tol=0)

    # Fallback when bandHarmonic/bandFreq attributes are absent.
    got_sc = pvd.band_power_datasets(multi, 'power')
    want_sc = [(1, 1.0, 'power_h1'), (3, 3.0, 'power_h3')]
    ck.check('power bands fallback from suffix', int(got_sc == want_sc), 1, tol=0)

    # Band labels: simple when freq == harm, explicit frequency when detuned.
    ck.check('band_label on harmonic', int(pvd.band_label(3, 3.0) == 'h = 3'), 1, tol=0)
    ck.check('band_label off harmonic',
             int(pvd.band_label(3, 2.85) == 'h = 3 (2.85 ωᵣ)'), 1, tol=0)

    # Theme band palette supplies non-empty colours in both light and dark modes.
    ck.check('light band palette non-empty',
             int(len(pvt.band_palette(pvt.tokens('light'))) >= 3), 1, tol=0)
    ck.check('dark band palette non-empty',
             int(len(pvt.band_palette(pvt.tokens('dark'))) >= 3), 1, tol=0)

    # Round-trip through a real HDF5 file if h5py is available.
    try:
        import h5py
    except ImportError:
        h5py = None

    if h5py is not None:
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, 'test_integrated_0.h5')
            p1 = np.array([1.0, 2.0, 3.0])
            p3 = np.array([0.1, 0.2, 0.3])
            p5 = np.array([0.01, 0.02, 0.03])
            with h5py.File(path, 'w') as f:
                f.create_dataset('powerSI', data=p1 + p3 + p5)
                for h, arr in ((1, p1), (3, p3), (5, p5)):
                    ds = f.create_dataset(f'powerSI_h{h}', data=arr)
                    ds.attrs['bandHarmonic'] = h
                    ds.attrs['bandFreq'] = float(h)
            with h5py.File(path, 'r') as f:
                bands = pvd.band_power_datasets(f, 'powerSI')
                ck.check('h5py band count', len(bands), 3, tol=0)
                ck.check('h5py band harmonics', [b[0] for b in bands], [1, 3, 5], tol=0)
                ck.check('h5py band freqs', [b[1] for b in bands], [1.0, 3.0, 5.0], tol=0)
                total = sum(f[b[2]][()] for b in bands)
                ck.check('h5py sum of bands == total', total, f['powerSI'][()], tol=1e-15)

    return ck.report()


if __name__ == '__main__':
    sys.exit(main())
