#!/usr/bin/env python3
"""Tests of compare_sase.py's gain-length measurement, on synthetic fields.

Usage: python3 testCompareSase.py

An unaveraged helical SASE run carries, besides the light the FEL amplifies, a
coherent near-DC field over the slippage length at each bunch end, of constant
amplitude and so of linearly growing energy.  Fitting a gain length to total
power reads 5 to 6% long because of it, at every mesh (UKFELs/Puffin#141).
These build a field with exactly that structure and a known growth rate.

Standard library only, and no h5dump: the readers are replaced.
"""

import cmath
import math
import os
import sys
import unittest

# Not implied under python -P / PYTHONSAFEPATH=1.
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import compare_sase as cs

RHO = 0.005
LAMR = 4.0 * math.pi * RHO
LG = 0.72                 # gain length put into the synthetic field
NODES = 12                # nodesPerLambdar
DZ2 = LAMR / (NODES - 1)
NZ2 = 4096
BUNCH = (4.0, 16.0)       # z2 extent of the amplified light
ZSAT = 18.0               # growth stops here
A0 = 1e-5                 # carrier amplitude at zbar = 0
PED = 0.043               # pedestal amplitude: about a fifth of the total energy where
                          # the fit window opens, as measured on the helical deck
ZBARS = [4 * LAMR * k for k in range(86)]


def carrier(zbar):
    return A0 * math.exp(0.5 * min(zbar, ZSAT) / LG)


def field(zbar, pedestal):
    """A_perp of a helical run: the carrier, and the DC field at the ends."""
    amp = carrier(zbar)
    out = []
    for i in range(NZ2):
        z2 = i * DZ2
        a = 0j
        if BUNCH[0] <= z2 <= BUNCH[1]:
            a = amp * cmath.exp(-1j * z2 / (2 * RHO))
        if pedestal and (z2 - BUNCH[1]) % (NZ2 * DZ2) <= 0.1 * zbar:
            a += 1j * PED
        out.append(a)
    return out


class GainLength(unittest.TestCase):

    def setUp(self):
        self.saved = cs.field_comps, cs.attr
        self.cache = {}

        def field_comps(d, k):
            if (d, k) not in self.cache:
                self.cache[d, k] = field(ZBARS[k], d == "pedestal")
            return [self.cache[d, k]], DZ2, ZBARS[k]

        def attr(path, name, default=None):
            if name == "zbarTotal":
                return ZBARS[int(path.rsplit("_", 1)[1][:-3])]
            if name == "qAveraged":
                return 0.0
            raise KeyError(name)

        cs.field_comps, cs.attr = field_comps, attr
#       Every other write is enough to fit, and keeps the test quick.
        self.ks = list(range(0, len(ZBARS), 2))

    def tearDown(self):
        cs.field_comps, cs.attr = self.saved

    def total(self, d):
        return [(ZBARS[k], sum(abs(a) ** 2 for a in cs.field_comps(d, k)[0][0]) * DZ2)
                for k in self.ks]

    def test_exact_exponential(self):
        tr = [(z, math.exp(min(z, ZSAT) / LG)) for z in ZBARS]
        lg, n = cs.gain_length(tr, cs.FITLO, cs.FITHI)
        self.assertAlmostEqual(lg, LG, places=10)
        self.assertGreater(n, 10)

    def test_accepts_traces_with_extra_columns(self):
        tr = [(z, math.exp(min(z, ZSAT) / LG), 0.1) for z in ZBARS]
        self.assertAlmostEqual(cs.gain_length(tr, cs.FITLO, cs.FITHI)[0], LG, places=10)

    def test_too_few_points_is_nan(self):
        lg, n = cs.gain_length([(0.0, 1e-3), (1.0, 1.0)], cs.FITLO, cs.FITHI)
        self.assertTrue(math.isnan(lg))
        self.assertEqual(n, 1)

    def test_degenerate_traces_are_nan(self):
        for tr, npts in (([], 0),
                         ([(1.0, 1e-3)] * 3 + [(2.0, 1.0)], 3),               # one zbar
                         ([(float(z), 2.0 ** -10) for z in range(4)] + [(9.0, 1.0)], 4)):  # flat
            lg, n = cs.gain_length(tr, cs.FITLO, cs.FITHI)
            self.assertTrue(math.isnan(lg))
            self.assertEqual(n, npts)

    def test_band_trace_ignores_the_bunch_end_pedestal(self):
        """In band the known gain length comes back; in total power it does not."""
        band = cs.band_trace("pedestal", self.ks, 0.5, RHO)
        lg_band = cs.gain_length(band, cs.FITLO, cs.FITHI)[0]
        lg_total = cs.gain_length(self.total("pedestal"), cs.FITLO, cs.FITHI)[0]
        self.assertLess(abs(lg_band / LG - 1.0), 2e-3)
        self.assertGreater(lg_total / LG - 1.0, 0.03)

    def test_band_trace_matches_total_without_a_pedestal(self):
        band = cs.band_trace("clean", self.ks, 0.5, RHO)
        for (zb, eb), (zt, et) in zip(band, self.total("clean")):
            self.assertEqual(zb, zt)
            self.assertLess(abs(eb / et - 1.0), 5e-3)


class AveragedRun(unittest.TestCase):
    """The averaged branch: Cartesian envelopes, with a harmonic band beside them."""

    N, DZ = 256, LAMR            # lambdarPerCell = 1
    BX, BY, B3 = 0.3, 0.4j, 5.0

    def setUp(self):
        self.saved = cs.field_comps, cs.attr, cs.comp_harmonics
        self.lpc = 1.0
#       B_x offset from the carrier by 32 bins of 256, 1/8 of a w/wr; B_y on it.
        bx = [self.BX * cmath.exp(2j * math.pi * i / 8) for i in range(self.N)]
        comps = [bx, [self.BY] * self.N, [self.B3] * self.N, [self.B3] * self.N]
        attrs = {"qAveraged": lambda: 1.0, "zbarTotal": lambda: 2.5,
                 "lambdarPerCell": lambda: self.lpc}
        cs.field_comps = lambda d, k: (comps, self.DZ, 2.5)
        cs.comp_harmonics = lambda d, k: [1, 1, 3, 3]
        cs.attr = lambda path, name, default=None: attrs[name]()

    def tearDown(self):
        cs.field_comps, cs.attr, cs.comp_harmonics = self.saved

    def test_band_half(self):
        for lpc, half in ((0.5, 0.5), (1.0, 0.5), (4.0, 0.125)):
            self.lpc = lpc
            self.assertEqual(cs.band_half("avg", 0), half)

    def test_band_trace_sums_both_polarisations_of_the_fundamental_only(self):
        (z, e), = cs.band_trace("avg", [0], 0.5, RHO)
        self.assertEqual(z, 2.5)
        self.assertAlmostEqual(e / (self.N * self.DZ), 0.3 ** 2 + 0.4 ** 2, places=12)

    def test_band_trace_cuts_at_the_band_edge(self):
        (_, e), = cs.band_trace("avg", [0], 0.1, RHO)
        self.assertAlmostEqual(e / (self.N * self.DZ), 0.4 ** 2, places=12)

    def test_bands_puts_the_offset_on_the_right_side_of_the_carrier(self):
        sp, averaged = cs.bands("avg", 0, RHO)
        self.assertTrue(averaged)
        x = [f for f, w in sp if abs(w / (self.N * self.DZ) - 0.09) < 1e-9]
        self.assertEqual(len(x), 1)
        self.assertAlmostEqual(x[0], 1.0 - 0.125, places=12)


if __name__ == "__main__":
    unittest.main()
