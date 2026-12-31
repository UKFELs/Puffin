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
import unittest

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


if __name__ == "__main__":
    unittest.main()
