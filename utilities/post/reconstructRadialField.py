#!/usr/bin/env python3
"""Reconstruct Cartesian (x, y) slices and per-mode power from a Puffin
cylindrical/radial field dump (*_aperp_*.h5).

Puffin writes cylindrical field dumps with Fortran shape (NR, nModes, NZ2, 2*nComp)
— i.e. C/h5py shape (2*nComp, NZ2, nModes, NR) — together with /r_grid,
/r_faces, /r_area, and /m_modes.

Example:
    python3 utilities/post/reconstructRadialField.py run_aperp_0.h5 --z2-index 10 --nx 85
"""

import argparse
import numpy as np
import h5py


def load_radial_field(h5_path, comp=0):
    """Return (A_complex[nz2, nModes, nr], r_grid, r_area, m_modes)."""
    with h5py.File(h5_path, "r") as f:
        aperp = f["aperp"]
        re = aperp[2 * comp, :, :, :]
        im = aperp[2 * comp + 1, :, :, :]
        r_grid = f["r_grid"][:]
        r_area = f["r_area"][:]
        m_modes = f["m_modes"][:]
    return re + 1j * im, r_grid, r_area, m_modes


def reconstruct_xy_slice(A_slice, r_grid, m_modes, x_coords, y_coords):
    """Reconstruct complex field A_perp(x, y) on a 2D Cartesian grid from
    azimuthal modes A_slice[nModes, nr]."""
    X, Y = np.meshgrid(x_coords, y_coords, indexing="ij")
    R = np.sqrt(X**2 + Y**2)
    Phi = np.arctan2(Y, X)

    out = np.zeros(R.shape, dtype=np.complex128)
    for im, m in enumerate(m_modes):
        # Match Puffin's near-axis convention: m=0 constant to r=0, |m|>=1 linear to 0
        left_val = A_slice[im, 0] if m == 0 else 0.0 + 0.0j
        r_ext = np.concatenate(([0.0], r_grid))
        a_ext = np.concatenate(([left_val], A_slice[im, :]))
        re_interp = np.interp(R, r_ext, a_ext.real, right=0.0)
        im_interp = np.interp(R, r_ext, a_ext.imag, right=0.0)
        out += (re_interp + 1j * im_interp) * np.exp(1j * m * Phi)
    return out


def mode_power(A_complex, r_area):
    """Return per-mode power P[nz2, nModes] using Parseval's theorem."""
    return np.sum((A_complex.real**2 + A_complex.imag**2) * r_area[None, None, :], axis=2)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("h5file", help="Path to Puffin cylindrical *_aperp_*.h5 file")
    parser.add_argument("--comp", type=int, default=0, help="0-based field component index")
    parser.add_argument("--z2-index", type=int, default=0, help="0-based z2 slice index")
    parser.add_argument("--nx", type=int, default=65, help="Cartesian output grid size")
    parser.add_argument("--out", default="", help="Optional .npz file to save reconstructed slice")
    args = parser.parse_args()

    A, r_grid, r_area, m_modes = load_radial_field(args.h5file, comp=args.comp)
    mpow = mode_power(A, r_area)
    tot_pow = np.sum(mpow, axis=1)

    print(f"Loaded {args.h5file}: nz2={A.shape[0]}, nModes={A.shape[1]} (m={m_modes.tolist()}), nr={A.shape[2]}")
    print(f"Max slice power: {tot_pow.max():.6e} at z2 index {int(np.argmax(tot_pow))}")
    for im, m in enumerate(m_modes):
        print(f"  m = {m:+d}: peak slice power = {mpow[:, im].max():.6e}")

    if args.out:
        r_max = r_grid[-1]
        xs = np.linspace(-r_max, r_max, args.nx)
        xy = reconstruct_xy_slice(A[args.z2_index], r_grid, m_modes, xs, xs)
        np.savez(args.out, x=xs, y=xs, field=xy, m_modes=m_modes, mode_power=mpow)
        print(f"Saved reconstructed slice to {args.out}")


if __name__ == "__main__":
    main()
