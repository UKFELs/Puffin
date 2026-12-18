#!/usr/bin/env python3
"""Write the SI-mode (qScaled = .false.) sliced dist files used by the
puffin_e2e_tests_si_dist_* tests.

    python3 make_si_dist.py          # rewrites si_dist.dist next to this file

Each slice takes two lines, in the order readLine reads them:
    t  gamma  x  y  sig_x  sig_y  px  py
    sig_gamma  sig_px  sig_py  Ne
Every column, and the header Dz2 / sigx1D / sigy1D, is in SI units: slice
positions and Dz2 in seconds, x, y and their spreads in metres, px, py and
their spreads as dx/dz, dy/dz (radians), gamma as the Lorentz factor. The
expected beam quantities the test checks are printed at the end.
"""
import os

QE = 1.602176634e-19

N_SLICES = 10
DT = 2.0e-15          # slice spacing, s
T_FRONT = 5.0e-15     # keep the beam off the z2 = 0 mesh edge
GAMMA = 196.695118
SIG_GAM = 0.004 * GAMMA
SIG_X = 25.0e-6       # m
SIG_XP = 50.0e-6      # rad
NE = 1.0e7            # electrons per slice -> 1e8 total, 16.02 pC
AW = 1.26893771
LAMBDA_W = 0.018
LAMBDA_R = 4.199107210409871e-07
RHO = 0.02322742


def main():
    here = os.path.dirname(os.path.abspath(__file__))
    path = os.path.join(here, "si_dist.dist")
    with open(path, "w") as fh:
        fh.write("Puffin dist file, SI units: test beam for the dist reader\n\n")
        fh.write(f"ipts = {N_SLICES:<10d}Dz2 = {DT:<24.15E}aw = {AW:<24.15E}"
                 f"lambdaw = {LAMBDA_W:<24.15E}lambdar = {LAMBDA_R:<24.15E}\n")
        fh.write(f"rho = {RHO:<24.15E}sigx1D = {SIG_X:<24.15E}"
                 f"sigy1D = {SIG_X:<24.15E}\n\n")
        fh.write("  t(s)  gamma  x  y  sig_x  sig_y  px  py\n")
        fh.write("  sig_gamma  sig_px  sig_py  Ne\n")
        fh.write("-" * 72 + "\n")
        for k in range(N_SLICES):
            t = T_FRONT + (k + 0.5) * DT
            fh.write(f"{t:<24.15E}{GAMMA:<24.15E}{0.0:<24.15E}{0.0:<24.15E}"
                     f"{SIG_X:<24.15E}{SIG_X:<24.15E}{0.0:<24.15E}{0.0:<24.15E}\n")
            fh.write(f"{SIG_GAM:<24.15E}{SIG_XP:<24.15E}{SIG_XP:<24.15E}"
                     f"{NE:<24.15E}\n")
    print(f"wrote {path}")
    print(f"beam length {N_SLICES * DT:.6e} s, charge {N_SLICES * NE * QE:.6e} C, "
          f"rms x' {SIG_XP:.6e}")


if __name__ == "__main__":
    main()
