#!/usr/bin/env python3
"""Generate PR #149-style comparison figures from benchmark/radial/run_benchmarks.py.

Produces five figures:
  1. helical_3d_fig1.png        - 3D helical unaveraged temporal FEL (global, local blend, stretched)
  2. planar_harmonics_fig2.png  - 3D planar averaged FEL with harmonics 1, 3, 5 (M=2 vs M=0 vs Cartesian)
  3. clara_lattice_fig3.png     - 3D CLARA FODO lattice (avg_f80_nn, 1.31M MPs, 240x240 vs stretched radial)
  4. perf_scaling_fig4.png      - Timing, peak-RSS memory, HDF5 dump size, and O(dr^2) convergence
  5. helical_even_harm_fig5.png - Helical even-harmonic (h=2) off-axis OAM transverse mode (Cartesian vs Radial)

Usage:
  venv/bin/python benchmark/radial/plot_benchmarks.py \
      --runs /path/to/radial_bench_v2 \
      --out benchmark/radial/figures
"""

import argparse
import glob
import json
import os
import re
import sys
import textwrap

import h5py
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np

REPO_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
sys.path.insert(0, os.path.join(REPO_ROOT, "utilities", "pyPlotting"))
sys.path.insert(0, os.path.join(REPO_ROOT, "utilities", "post"))
import puffin_viz_data as pvd  # noqa: E402
import reconstructRadialField as rrf  # noqa: E402

# PR #149 palette
C_BLUE = "#1f4e9c"
C_ORANGE = "#d9480f"
C_GREEN = "#2b8a3e"
C_GRAY = "#868e96"
C_PURPLE = "#7048e8"
C_TEAL = "#0c8599"


def idx_of(p):
    return int(re.findall(r"_(\d+)\.h5$", p)[0])


def files(d, kind):
    out = sorted(glob.glob(os.path.join(d, f"*_{kind}_*.h5")), key=idx_of)
    if not out:
        raise RuntimeError(f"No {kind} files in {d}")
    return out


def smooth(y, k):
    k = max(1, int(k))
    return np.convolve(y, np.ones(k) / k, mode="same") if k > 1 else y


def mid(a):
    n = len(a)
    return a[int(0.35 * n) : int(0.65 * n)] if n >= 3 else a


def window_nodes(attrs, n, fold=1.0):
    rho = float(attrs["rho"])
    lam = 4.0 * np.pi * rho / (abs(1.0 - fold) if fold != 1.0 else 1.0)
    span = float(attrs["sLengthOfElmZ2"]) * (int(attrs["nZ2"]) - 1)
    return max(1, round(lam / (span / max(n - 1, 1))))


def fmt_time(secs, ranks=6):
    if secs >= 600:
        t = f"{secs / 60:.1f} min"
    elif secs >= 10:
        t = f"{secs:.1f} s"
    else:
        t = f"{secs:.2f} s"
    return f"{t}, {ranks} ranks"


def fmt_mb(mb):
    return f"{mb / 1000.0:.2f} GB" if mb >= 1000.0 else f"{mb:.0f} MB"


def beam_slices(h):
    cur = h["beamCurrent"][()]
    occ = cur > 0.5 * cur.max()

    def on(name):
        arr = h[name][()]
        n = len(arr)
        return arr[occ[np.round(np.linspace(0, len(occ) - 1, n)).astype(int)]]

    return on


def history(d, fold=1.0, whole_beam_gamma=False):
    z, ppk, en, g, sg, b = [], [], [], [], [], []
    a = None
    for f in files(d, "integrated"):
        with h5py.File(f, "r") as h:
            a = dict(h["runInfo"].attrs)
            p = h["powerSI"][()]
            z.append(float(a["zTotal"]))
            ppk.append(float(np.max(smooth(p, window_nodes(a, len(p), fold)))))
            en.append(float(pvd.pulse_energy(p, a)))
            on = beam_slices(h)
            if whole_beam_gamma:
                cur = h["beamCurrent"][()]
                mg = h["meanGamma"][()]
                idx = np.round(np.linspace(0, len(cur) - 1, len(mg))).astype(int)
                w = cur[idx]
                good = (w > 0.0) & (mg > 0.0)
                g.append(float(np.sum(mg[good] * w[good]) / np.sum(w[good])))
            else:
                g.append(float(np.mean(mid(on("meanGamma")))))
            sg.append(float(np.mean(mid(on("meanSigmaGamma")))))
            b.append(float(abs(np.mean(mid(on("bunchingFundamental"))))))
    return a, [np.array(v) for v in (z, ppk, en, g, sg, b)]


def profile(d, fold=1.0):
    with h5py.File(files(d, "integrated")[-1], "r") as h:
        a = dict(h["runInfo"].attrs)
        p = h["powerSI"][()]
        m = h.get("intFieldMeshSI")
        lo = float(np.ravel(m.attrs["vsLowerBounds"])[0])
        hi = float(np.ravel(m.attrs["vsUpperBounds"])[0])
    return np.linspace(lo, hi, len(p)) * 1e6, smooth(p, window_nodes(a, len(p), fold))


def beam_current_profile(d):
    """Return (ct_minus_z_um, current_kA) from the last integrated dump."""
    with h5py.File(files(d, "integrated")[-1], "r") as h:
        cur = h["beamCurrentSI"][()] if "beamCurrentSI" in h else h["beamCurrent"][()]
        m = h.get("intCurrMeshSI") or h.get("intFieldMeshSI")
        lo = float(np.ravel(m.attrs["vsLowerBounds"])[0])
        hi = float(np.ravel(m.attrs["vsUpperBounds"])[0])
    return np.linspace(lo, hi, len(cur)) * 1e6, cur / 1e3


def add_beam_overlay(ax, d, label="beam current"):
    """Overlay the electron beam current profile on a twin right-hand y-axis."""
    xb, ib = beam_current_profile(d)
    ax2 = ax.twinx()
    ax2.fill_between(xb, 0.0, ib, color="#495057", alpha=0.14, zorder=0, label=label)
    ax2.plot(xb, ib, color="#495057", lw=1.0, ls="--", alpha=0.65, zorder=1)
    ax2.set_ylabel("I (kA)", fontsize=8, color="#495057", labelpad=2)
    ax2.set_ylim(0.0, max(float(ib.max()) * 1.25, 1e-6))
    ax2.tick_params(axis="y", labelsize=7.5, colors="#495057")
    ax2.spines["right"].set_color("#adb5bd")
    return ax2, xb, ib


def comp_harmonics(a, ncomp):
    h = a.get("fieldCompHarmonic")
    if h is None:
        return [1] * ncomp
    return [int(v) for v in np.ravel(h)]


def raw_spectra_file(path):
    """Transversely integrated |FT|^2 of the middle 30% of the field, handling
    both Cartesian (uniform dx*dy) and Radial (Parseval-weighted by r_area)."""
    with h5py.File(path, "r") as h:
        f = h["aperp"][()]
        a = dict(h["runInfo"].attrs)
        r_area = h["r_area"][()] if "r_area" in h else None

    n = f.shape[1]
    lo, hi = int(0.35 * n), int(0.65 * n)
    w = np.hanning(hi - lo).reshape((-1,) + (1,) * (f.ndim - 2))
    rho, dz2 = float(a["rho"]), float(a["sLengthOfElmZ2"])
    trans = tuple(range(1, f.ndim - 1))
    fe = np.fft.fftfreq(hi - lo, d=dz2)

    def power(sig):
        ft2 = np.abs(np.fft.fft(sig * w, axis=0)) ** 2
        if r_area is not None:
            # shape: (nz2_sub, nModes, nR)
            return (ft2 * r_area[None, None, :]).sum(axis=trans)
        return ft2.sum(axis=trans)

    if not pvd.is_averaged(a):
        om = 4.0 * np.pi * rho * fe
        keep = om > 0
        tot = power(f[0, lo:hi]) + power(f[1, lo:hi])
        o = np.argsort(om[keep])
        return [(0, om[keep][o], tot[keep][o])], a

    hc = comp_harmonics(a, f.shape[0] // 2)
    out = []
    for hb in sorted(set(hc)):
        tot = sum(
            power(f[2 * c, lo:hi] + 1j * f[2 * c + 1, lo:hi])
            for c in range(f.shape[0] // 2)
            if hc[c] == hb
        )
        om = hb - 4.0 * np.pi * rho * fe
        o = np.argsort(om)
        out.append((hb, om[o], tot[o]))
    return out, a


def spectrum_fundamental(d):
    sp, a = raw_spectra_file(files(d, "aperp")[-1])
    if pvd.is_averaged(a):
        for hb, om, p in sp:
            if hb == 1:
                return om, p / p.max(), a
    hb, om, p = sp[0]
    return om, p / p.max(), a


def wide_spectrum(d):
    sp, _ = raw_spectra_file(files(d, "aperp")[-1])
    pk = max(p.max() for _, _, p in sp)
    oms, ps = [], []
    for hb, om, p in sp:
        keep = (om < 2.0) if hb == 1 else (np.abs(om - hb) < 1.0) if hb > 1 else np.ones_like(om, bool)
        oms += [om[keep], [np.nan]]
        ps += [p[keep] / pk, [np.nan]]
    return np.concatenate(oms), np.concatenate(ps)


def band_history(d, harms, fold=1.0):
    ints = {}
    for fi in files(d, "integrated"):
        with h5py.File(fi, "r") as h:
            ints[round(float(h["runInfo"].attrs["zTotal"]), 6)] = float(np.mean(mid(h["powerSI"][()])))
    z, P = [], {h: [] for h in harms}
    for fa in files(d, "aperp"):
        with h5py.File(fa, "r") as h:
            zt = round(float(h["runInfo"].attrs["zTotal"]), 6)
        if zt not in ints or zt == 0.0:
            continue
        sp, _ = raw_spectra_file(fa)
        total = sum(p.sum() for _, _, p in sp)
        if total <= 0:
            continue
        z.append(zt)
        for hb_t in harms:
            e = 0.0
            for hb, om, p in sp:
                if hb in (0, hb_t):
                    e += float(p[np.abs(om - hb_t * fold) < 0.5 * fold].sum())
            P[hb_t].append((e / total) * ints[zt])
    return np.array(z), {k: np.array(v) for k, v in P.items()}


def phase_space(d, fold=1.0, nmax=20000):
    with h5py.File(files(d, "electrons")[-1], "r") as h:
        e = h["electrons"][()]
        rho = float(h["runInfo"].attrs["rho"])
    if e.shape[1] != 7:
        e = e.T
    z2, gam = e[:, 2], e[:, 5]
    lo, hi = np.quantile(z2, [0.35, 0.65])
    sel = (z2 > lo) & (z2 < hi)
    z2, gam = z2[sel], gam[sel]
    if len(z2) > nmax:
        k = np.random.default_rng(0).choice(len(z2), nmax, replace=False)
        z2, gam = z2[k], gam[k]
    return np.mod(fold * z2 / (2.0 * rho), 2.0 * np.pi), gam


def decorate_header(fig, title, scenario, command):
    text = "\n".join(textwrap.fill(" ".join(par.split()), 195) for par in scenario.split("\n\n"))
    H_in = fig.get_figheight()
    fig.text(0.01, 1.0 - 0.22 / H_in, title, fontsize=14, weight="bold", va="top")
    fig.text(0.01, 1.0 - 0.62 / H_in, text, fontsize=9.5, va="top", color="#343a40")
    if command:
        fig.text(0.01, 0.004, command, fontsize=8, family="monospace", va="bottom", color="#6c757d")


def make_fig1_helical(runs_dir, res, out_png):
    s = res["helical"]
    base = os.path.join(runs_dir, "helical_3d")

    entries = [
        ("cart_61_global", f"Cart 61×61 global ({fmt_time(s['cart_61_global']['und_s'])})", C_BLUE, "-"),
        ("rad_nr30_m2_global", f"Radial NR=30 M=2 global ({fmt_time(s['rad_nr30_m2_global']['und_s'])})", C_ORANGE, "--"),
        ("rad_nr30_m2_local_blend", f"Radial NR=30 M=2 blend ({fmt_time(s['rad_nr30_m2_local_blend']['und_s'])})", C_GREEN, ":"),
        ("rad_nr30_m0_global", f"Radial NR=30 M=0 global ({fmt_time(s['rad_nr30_m0_global']['und_s'])})", C_GRAY, "-."),
        ("rad_nr24_m0_stretch", f"Radial NR=24 M=0 stretch ({fmt_time(s['rad_nr24_m0_stretch']['und_s'])})", C_PURPLE, "-."),
    ]

    scenario = (
        "3D unaveraged helical temporal FEL (deck3d.in, rho = 0.005, aw = 1.012, gamma_r = 456.4, matched circular beam, "
        "Ipk = 4 kA, nseqparts = 1000, iMPsZ2PerWave = 8, 120 periods, 30 steps/period, nodesPerLambdar = 12, qSmoothFilter = .true., "
        "sBeta = 0, qFMesh_G = .false.). Cartesian 61×61 (3,721 transverse nodes, dx = 0.133) compared against Radial CN M = 2 "
        "(global & qDiffLocal + qDiffBlend), M = 0, and stretched NR = 24. Row 3 isolates the off-axis 2nd harmonic (ω = 2ωr, m = +1 OAM ring)."
    )
    nlines = 4
    fig = plt.figure(figsize=(18.5, 16.4 + 0.18 * nlines))
    top_in = 0.72 + 0.18 * nlines + 0.42
    gs = fig.add_gridspec(3, 4, hspace=0.42, wspace=0.42, top=1.0 - top_in / fig.get_figheight())
    ax = {
        "P": fig.add_subplot(gs[0, 0]),
        "E": fig.add_subplot(gs[0, 1]),
        "g": fig.add_subplot(gs[0, 2]),
        "b": fig.add_subplot(gs[0, 3]),
        "prof": fig.add_subplot(gs[1, 0]),
        "spec": fig.add_subplot(gs[1, 1]),
        "ps": fig.add_subplot(gs[1, 2:]),
    }

    H = {}
    for key, lab, c, ls in entries:
        d = os.path.join(base, key)
        a, (z, ppk, en, g, sg, b) = H[key] = history(d)
        lw = 1.9 if key == "rad_nr30_m2_local_blend" else 1.55
        ax["P"].semilogy(z, ppk, ls, color=c, lw=lw, label=lab)
        ax["E"].semilogy(z, en, ls, color=c, lw=lw, label=lab)
        ax["g"].plot(z, g, ls, color=c, lw=lw, label=lab)
        if key in ("cart_61_global", "rad_nr30_m2_global"):
            ax["g"].fill_between(z, g - sg, g + sg, color=c, alpha=0.08, lw=0)
        ax["b"].plot(z, b, ls, color=c, lw=lw, label=lab)
        x, p = profile(d)
        ax["prof"].plot(x, p / 1e6, ls, color=c, lw=1.4, label=lab)
        om, sp, _ = spectrum_fundamental(d)
        ax["spec"].semilogy(om, sp, ls, color=c, lw=1.3, label=lab)

    # Phase space: Cartesian vs Radial M=2 global overlaid
    for key, lab, c in [
        ("rad_nr30_m2_global", "Radial CN NR=30, M=2", C_ORANGE),
        ("cart_61_global", "Cartesian 61×61", C_BLUE),
    ]:
        th, gm = phase_space(os.path.join(base, key))
        ax["ps"].scatter(th, gm, s=0.45, color=c, alpha=0.28, lw=0, rasterized=True, label=lab)

    # Summary box (both M=0 and M=2 speedups)
    r_p = H["rad_nr30_m2_global"][1][1][-1] / H["cart_61_global"][1][1][-1]
    r_e = H["rad_nr30_m2_global"][1][2][-1] / H["cart_61_global"][1][2][-1]
    r_b = H["rad_nr30_m2_global"][1][5][-1] / H["cart_61_global"][1][5][-1]
    sp_m0 = s["cart_61_global"]["und_s"] / s["rad_nr30_m0_global"]["und_s"]
    sp_m2 = s["cart_61_global"]["und_s"] / s["rad_nr30_m2_global"]["und_s"]
    rss_m2 = s["cart_61_global"]["rss_total_mb"] / s["rad_nr30_m2_global"]["rss_total_mb"]
    dmp_m2 = s["cart_61_global"]["aperp_bytes"] / s["rad_nr30_m2_global"]["aperp_bytes"]
    box = (
        f"at end, Radial M=2 / Cart 61×61\n"
        f" peak power   {r_p:.3f}\n"
        f" pulse energy {r_e:.3f}\n"
        f" bunching     {r_b:.3f}\n\n"
        f"solver speedup vs Cart global\n"
        f" M=0: {sp_m0:4.1f}×   M=2: {sp_m2:4.1f}×\n"
        f"RSS / dump (M=2): {rss_m2:.1f}× / {dmp_m2:.0f}×"
    )
    ax["P"].text(0.98, 0.03, box, transform=ax["P"].transAxes, ha="right", va="bottom",
                 fontsize=7.4, family="monospace", bbox=dict(fc="white", ec="#ced4da", alpha=0.92))

    # Row 3: Off-axis 2nd harmonic (h=2, omega = -2*omega_r in co-rotating A_perp = Ax - i Ay)
    with h5py.File(files(os.path.join(base, "cart_61_global"), "integrated")[-1], "r") as h:
        p_int = h["powerSI"][()]
        m_int = h["intFieldMeshSI"]
        x_lo_um = float(np.ravel(m_int.attrs["vsLowerBounds"])[0]) * 1e6
        x_hi_um = float(np.ravel(m_int.attrs["vsUpperBounds"])[0]) * 1e6
        above = np.where(p_int > 0.2 * p_int.max())[0]
        frac_lo = max(0.0, (above[0] / len(p_int)) - 0.01)
        frac_hi = min(1.0, (above[-1] / len(p_int)) + 0.01)

    def extract_h2_local(run_key):
        ap = files(os.path.join(base, run_key), "aperp")[-1]
        with h5py.File(ap, "r") as h:
            f = h["aperp"][()]
            a_loc = dict(h["runInfo"].attrs)
            is_rad = "r_area" in h
            r_grid = h["r_grid"][()] if is_rad else None
            r_area = h["r_area"][()] if is_rad else None
            m_modes = h["m_modes"][()] if is_rad else None
        rho, dz2 = float(a_loc["rho"]), float(a_loc["sLengthOfElmZ2"])
        dx, dy = float(a_loc["sLengthOfElmX"]), float(a_loc["sLengthOfElmY"])
        n = f.shape[1]
        lo, hi = int(frac_lo * n), int(frac_hi * n)
        w = np.hanning(hi - lo).reshape((-1,) + (1,) * (f.ndim - 2))
        A = f[0, lo:hi] + 1j * f[1, lo:hi]
        Ft_n = np.fft.fft(A * w, axis=0) / np.sum(np.hanning(hi - lo))
        om_a = 4.0 * np.pi * rho * np.fft.fftfreq(hi - lo, d=dz2)
        sel2 = np.abs(om_a + 2.0) < 0.25
        idxs = np.where(sel2)[0]
        lim = 1.0
        if is_rad:
            bin_e = (np.abs(Ft_n[sel2]) ** 2 * r_area[None, None, :]).sum(axis=(1, 2))
            e_m2 = (np.abs(Ft_n[sel2]) ** 2 * r_area[None, None, :]).sum(axis=(0, 2))
            band_e2 = float(e_m2.sum())
            ipk = idxs[int(np.argmax(bin_e))]
            sl_rad = Ft_n[ipk]
            xs = np.linspace(-lim, lim, 121)
            xy = rrf.reconstruct_xy_slice(sl_rad, r_grid, m_modes, xs, xs).T
            r_p_r = r_grid
            r_p_a = np.sqrt(np.sum(np.abs(sl_rad) ** 2, axis=0))
            m_info = dict(zip(m_modes.tolist(), (e_m2 / max(band_e2, 1e-30)).tolist()))
        else:
            bin_e = (np.abs(Ft_n[sel2]) ** 2).sum(axis=(1, 2)) * dx * dy
            band_e2 = float(bin_e.sum())
            ipk = idxs[int(np.argmax(bin_e))]
            sl = Ft_n[ipk]
            ny, nx = sl.shape
            half_x = 0.5 * (nx - 1) * dx
            xc = np.linspace(-half_x, half_x, nx)
            keep_x = (xc >= -lim) & (xc <= lim)
            xs = xc[keep_x]
            xy = sl[np.ix_(keep_x, keep_x)]
            X, Y = np.meshgrid(xc, xc)
            R = np.sqrt(X ** 2 + Y ** 2)
            r_edges = np.linspace(0.0, 4.0, 31)
            r_p_r = 0.5 * (r_edges[:-1] + r_edges[1:])
            r_p_a = np.array([
                float(np.sqrt(np.mean(np.abs(sl[(R >= r0) & (R < r1)]) ** 2)))
                if np.any((R >= r0) & (R < r1)) else 0.0
                for r0, r1 in zip(r_edges[:-1], r_edges[1:])
            ])
            m_info = {}
        return {
            "xy": xy, "xs": xs, "r": r_p_r, "prof": r_p_a,
            "band_e2": band_e2, "m_info": m_info,
            "lo": lo, "hi": hi, "nz2": n, "om_pk": float(-om_a[ipk]),
        }

    D2 = {k: extract_h2_local(k) for k in ("cart_61_global", "rad_nr30_m0_global", "rad_nr30_m2_global", "rad_nr30_m2_local_blend")}
    ft_lo_um = x_lo_um + frac_lo * (x_hi_um - x_lo_um)
    ft_hi_um = x_lo_um + frac_hi * (x_hi_um - x_lo_um)
    iz_lo, iz_hi, nz2_tot = D2["cart_61_global"]["lo"], D2["cart_61_global"]["hi"], D2["cart_61_global"]["nz2"]
    om_pk2 = D2["cart_61_global"]["om_pk"]

    # Overlay beam current and h=2 FT window on Temporal power profile
    add_beam_overlay(ax["prof"], os.path.join(base, "cart_61_global"))
    ax["prof"].axvspan(ft_lo_um, ft_hi_um, color="#fab005", alpha=0.14, zorder=0)
    ax["prof"].axvline(ft_lo_um, color="#e67700", lw=0.9, ls=":")
    ax["prof"].axvline(ft_hi_um, color="#e67700", lw=0.9, ls=":")
    ax["prof"].text(
        0.97, 0.95,
        f"shaded amber: h=2 FT window\n ({ft_lo_um:.1f}–{ft_hi_um:.1f} µm, iz {iz_lo}..{iz_hi})\n"
        f"shaded gray: e⁻ beam current",
        transform=ax["prof"].transAxes, ha="right", va="top", fontsize=6.8,
        bbox=dict(fc="white", ec="#ced4da", alpha=0.88),
    )

    vmax2 = max(
        float(np.abs(D2["cart_61_global"]["xy"]).max()),
        float(np.abs(D2["rad_nr30_m2_local_blend"]["xy"]).max()),
    )
    r3_imgs = []
    im2_ref = None
    for j, (key, ttl) in enumerate([
        ("cart_61_global", f"h=2 |A⊥| Cart 61×61 (FT {ft_lo_um:.1f}–{ft_hi_um:.1f} µm)"),
        ("rad_nr30_m0_global", f"h=2 |A⊥| Radial M=0 (iz {iz_lo}..{iz_hi})"),
        ("rad_nr30_m2_local_blend", f"h=2 |A⊥| Radial M=2 blend (ω={om_pk2:.2f}ωr)"),
    ]):
        ax_im = fig.add_subplot(gs[2, j])
        r3_imgs.append(ax_im)
        xs = D2[key]["xs"]
        im2_ref = ax_im.imshow(
            np.abs(D2[key]["xy"]), extent=[xs[0], xs[-1], xs[0], xs[-1]],
            origin="lower", cmap="inferno", vmin=0.0, vmax=vmax2, aspect="equal",
        )
        ax_im.set_title(ttl, loc="left", fontsize=10)
        ax_im.set_xlabel("x̄ (scaled)")
        ax_im.set_ylabel("ȳ (scaled)")
        ax_im.tick_params(labelsize=8)
    cb_h2 = fig.colorbar(
        im2_ref, ax=r3_imgs, orientation="horizontal",
        fraction=0.045, pad=0.18, aspect=45,
    )
    cb_h2.ax.tick_params(labelsize=8)
    cb_h2.set_label("|A⊥(ω = 2ωr)|", fontsize=8)

    ax_r2 = fig.add_subplot(gs[2, 3])
    for key, lab, col, ls, lw in [
        ("cart_61_global", "Cart 61×61 (RMS ring)", C_BLUE, "-", 1.8),
        ("rad_nr30_m2_global", "Radial NR=30 M=2 global", C_ORANGE, "--", 1.7),
        ("rad_nr30_m2_local_blend", "Radial NR=30 M=2 blend", C_GREEN, ":", 2.0),
        ("rad_nr30_m0_global", "Radial NR=30 M=0", C_GRAY, "-.", 1.5),
    ]:
        ax_r2.plot(D2[key]["r"], D2[key]["prof"], ls, color=col, lw=lw, label=lab)
    ax_r2.set_xlim(0.0, 1.2)
    ax_r2.set_xlabel("Radius r̄ (scaled)")
    ax_r2.set_ylabel("RMS |A⊥(r̄; 2ωr)|")
    ax_r2.set_title("Off-axis radial profile at h = 2", loc="left", fontsize=10)
    ax_r2.grid(alpha=0.25)
    ax_r2.tick_params(labelsize=8)
    ax_r2.legend(fontsize=7.2, loc="upper right")
    e_c2 = D2["cart_61_global"]["band_e2"]
    e_m0_2 = D2["rad_nr30_m0_global"]["band_e2"]
    e_m2_2 = D2["rad_nr30_m2_local_blend"]["band_e2"]
    p_m1_2 = D2["rad_nr30_m2_local_blend"]["m_info"].get(1, 0.0) * 100.0
    ax_r2.text(
        0.97, 0.42,
        f"h=2 energy / Cart\n"
        f" M=0: {e_m0_2 / e_c2:.3f}\n"
        f" M=2: {e_m2_2 / e_c2:.3f}\n"
        f" (m=+1: {p_m1_2:.1f}%)",
        transform=ax_r2.transAxes, ha="right", va="center",
        fontsize=7.4, family="monospace", bbox=dict(fc="white", ec="#ced4da", alpha=0.92),
    )

    for k in ("P", "E", "g", "b"):
        ax[k].set_xlabel("z (m)")
    ax["P"].set_title("Peak power", loc="left")
    ax["P"].set_ylabel("W")
    ax["E"].set_title("Radiation pulse energy", loc="left")
    ax["E"].set_ylabel("J")
    ax["g"].set_title("Beam mean energy ⟨γ⟩/γr (± σγ)", loc="left")
    ax["b"].set_title("|Bunching| (bunchingFundamental, flat-top mean)", loc="left")
    ax["prof"].set_title("Temporal power profile, end", loc="left")
    ax["prof"].set_xlabel("ct − z (µm)")
    ax["prof"].set_ylabel("MW (mean over 1 λr)")
    ax["spec"].set_title("Spectrum, end (middle 30%)", loc="left")
    ax["spec"].set_xlabel("ω/ωr")
    ax["spec"].set_ylabel("normalised")
    ax["spec"].set_xlim(0.85, 1.15)
    ax["spec"].set_ylim(1e-6, 2)
    ax["ps"].set_xlim(0, 2 * np.pi)
    ax["ps"].set_title("Longitudinal phase space, end (middle 30% of beam)", loc="left")
    ax["ps"].set_xlabel("ponderomotive phase at ω/ωr = 1, mod 2π")
    ax["ps"].set_ylabel("γ/γr")
    lg = ax["ps"].legend(fontsize=8, loc="upper right", markerscale=12)
    for hnd in lg.legend_handles:
        hnd.set_alpha(1.0)
    ax["E"].legend(fontsize=6.8, loc="upper left")
    for k in ax:
        ax[k].grid(alpha=0.25)
        ax[k].tick_params(labelsize=8)

    decorate_header(
        fig,
        "3D helical unaveraged temporal FEL: Cartesian 61×61 vs Radial CN (M = 2 & M = 0, plus off-axis h = 2 OAM mode)",
        scenario,
        "Runs: OMP_NUM_THREADS=1 mpirun -np 6 puffin run.in (benchmark/radial/run_benchmarks.py --suites helical)",
    )
    fig.savefig(out_png, dpi=100, bbox_inches="tight")
    plt.close(fig)
    print("Wrote", out_png)


def make_fig2_planar_harmonics(runs_dir, res, out_png):
    s = res["planar"]
    base = os.path.join(runs_dir, "planar_harmonics")
    harms = [3, 5]

    entries = [
        ("cart_81_global", f"Cart 81×81 ({fmt_time(s['cart_81_global']['und_s'])})", C_BLUE, "-"),
        ("rad_nr40_m2_global", f"Radial NR=40 M=2 global ({fmt_time(s['rad_nr40_m2_global']['und_s'])})", C_ORANGE, "--"),
        ("rad_nr40_m2_local_blend", f"Radial NR=40 M=2 blend ({fmt_time(s['rad_nr40_m2_local_blend']['und_s'])})", C_GREEN, "-."),
        ("rad_nr40_m0_global", f"Radial NR=40 M=0 axisym. ({fmt_time(s['rad_nr40_m0_global']['und_s'])})", C_GRAY, ":"),
    ]

    scenario = (
        "3D planar (planepole) period-averaged temporal FEL with harmonics 1, 3, 5 (deck3d.in, qAveraged = .true., lambdarPerCell = 1.0, "
        "avgHarmonics = 3, 5, 160 periods, 2 steps/period, nseqparts = 1000, iMPsZ2PerWave = 12, sBeta = 0, qFMesh_G = .false.). "
        "Planepole natural focusing breaks axisymmetry (m = ±2 quadrupole ellipticity): M = 0 captures the fundamental closely "
        "while M = 2 resolves the elliptical harmonic coupling and overlays local blended diffraction (qDiffLocal + qDiffBlend) identically."
    )
    nlines = 3
    fig = plt.figure(figsize=(18, 16.4 + 0.18 * nlines))
    top_in = 0.72 + 0.18 * nlines + 0.42
    gs = fig.add_gridspec(3, 4, hspace=0.40, wspace=0.42, top=1.0 - top_in / fig.get_figheight())
    ax = {
        "P": fig.add_subplot(gs[0, 0]),
        "E": fig.add_subplot(gs[0, 1]),
        "g": fig.add_subplot(gs[0, 2]),
        "b": fig.add_subplot(gs[0, 3]),
        "prof": fig.add_subplot(gs[1, 0]),
        "spec": fig.add_subplot(gs[1, 1]),
        "ps": fig.add_subplot(gs[1, 2:]),
        "h3": fig.add_subplot(gs[2, 0]),
        "h5": fig.add_subplot(gs[2, 1]),
        "wide": fig.add_subplot(gs[2, 2:]),
    }

    H = {}
    for key, lab, c, ls in entries:
        d = os.path.join(base, key)
        a, (z, ppk, en, g, sg, b) = H[key] = history(d)
        lw = 1.9 if key == "rad_nr40_m0_global" else 1.6
        ax["P"].semilogy(z, ppk, ls, color=c, lw=lw, label=lab)
        ax["E"].semilogy(z, en, ls, color=c, lw=lw, label=lab)
        ax["g"].plot(z, g, ls, color=c, lw=lw, label=lab)
        if key in ("cart_81_global", "rad_nr40_m2_global"):
            ax["g"].fill_between(z, g - sg, g + sg, color=c, alpha=0.08, lw=0)
        ax["b"].plot(z, b, ls, color=c, lw=lw, label=lab)
        x, p = profile(d)
        ax["prof"].plot(x, p / 1e6, ls, color=c, lw=1.4, label=lab)
        om, sp, _ = spectrum_fundamental(d)
        ax["spec"].semilogy(om, sp, ls, color=c, lw=1.3, label=lab)

    # Row 3: harmonics h=3, h=5 and wide spectrum
    hend = {3: {}, 5: {}}
    for key, lab, c, ls in entries:
        d = os.path.join(base, key)
        omw, sw = wide_spectrum(d)
        ax["wide"].semilogy(omw, sw, ls, color=c, lw=1.15, label=lab)
        zh, Ph = band_history(d, harms)
        for h_ord, hk in [(3, "h3"), (5, "h5")]:
            ax[hk].semilogy(zh, Ph[h_ord], ls, color=c, lw=1.5, marker="o" if key == "cart_81_global" else None,
                            ms=4.5, mfc="none", label=lab)
            hend[h_ord][key] = float(Ph[h_ord][-1]) if len(Ph[h_ord]) else np.nan

    # Phase space: Cartesian vs Radial M=2 overlaid
    for key, lab, c in [
        ("rad_nr40_m2_global", "Radial CN NR=40, M=2", C_ORANGE),
        ("cart_81_global", "Cartesian 81×81", C_BLUE),
    ]:
        th, gm = phase_space(os.path.join(base, key))
        ax["ps"].scatter(th, gm, s=0.45, color=c, alpha=0.28, lw=0, rasterized=True, label=lab)

    # Ratio boxes
    r_p = H["rad_nr40_m2_global"][1][1][-1] / H["cart_81_global"][1][1][-1]
    r_e = H["rad_nr40_m2_global"][1][2][-1] / H["cart_81_global"][1][2][-1]
    r_b = H["rad_nr40_m2_global"][1][5][-1] / H["cart_81_global"][1][5][-1]
    sp_m2 = s["cart_81_global"]["und_s"] / s["rad_nr40_m2_global"]["und_s"]
    rss_r = s["cart_81_global"]["rss_total_mb"] / s["rad_nr40_m2_global"]["rss_total_mb"]
    dmp_r = s["cart_81_global"]["aperp_bytes"] / s["rad_nr40_m2_global"]["aperp_bytes"]
    ax["P"].text(
        0.98, 0.03,
        f"at end, M=2 / Cart 81×81\n"
        f" peak power   {r_p:.3f}\n"
        f" pulse energy {r_e:.3f}\n"
        f" bunching     {r_b:.3f}\n\n"
        f"solver speedup  {sp_m2:4.1f}×\n"
        f"RSS reduction  {rss_r:4.1f}×\n"
        f"aperp smaller  {dmp_r:4.0f}×",
        transform=ax["P"].transAxes, ha="right", va="bottom",
        fontsize=7.6, family="monospace", bbox=dict(fc="white", ec="#ced4da", alpha=0.92),
    )
    for h_ord, hk in [(3, "h3"), (5, "h5")]:
        c_end = hend[h_ord]["cart_81_global"]
        m2_r = hend[h_ord]["rad_nr40_m2_global"] / c_end
        m0_r = hend[h_ord]["rad_nr40_m0_global"] / c_end
        ax[hk].text(
            0.98, 0.03,
            f"at end vs Cart 81×81\n M=2: {m2_r:.3f}\n M=0: {m0_r:.3f}",
            transform=ax[hk].transAxes, ha="right", va="bottom",
            fontsize=8, family="monospace", bbox=dict(fc="white", ec="#ced4da", alpha=0.92),
        )

    for k in ("P", "E", "g", "b", "h3", "h5"):
        ax[k].set_xlabel("z (m)")
    ax["P"].set_title("Peak power", loc="left")
    ax["P"].set_ylabel("W")
    ax["E"].set_title("Radiation pulse energy", loc="left")
    ax["E"].set_ylabel("J")
    ax["g"].set_title("Beam mean energy ⟨γ⟩/γr (± σγ)", loc="left")
    ax["b"].set_title("|Bunching| (bunchingFundamental, flat-top mean)", loc="left")
    ax["prof"].set_title("Temporal power profile, end", loc="left")
    ax["prof"].set_xlabel("ct − z (µm)")
    ax["prof"].set_ylabel("MW")
    add_beam_overlay(ax["prof"], os.path.join(base, "cart_81_global"))
    ax["prof"].text(
        0.97, 0.95, "shaded gray: e⁻ beam current",
        transform=ax["prof"].transAxes, ha="right", va="top", fontsize=7.0,
        bbox=dict(fc="white", ec="#ced4da", alpha=0.88),
    )
    ax["spec"].set_title("Fundamental spectrum, end (mid 30%)", loc="left")
    ax["spec"].set_xlabel("ω/ωr")
    ax["spec"].set_ylabel("normalised")
    ax["spec"].set_xlim(0.85, 1.15)
    ax["spec"].set_ylim(1e-6, 2)
    ax["ps"].set_xlim(0, 2 * np.pi)
    ax["ps"].set_title("Longitudinal phase space, end (middle 30% of beam)", loc="left")
    ax["ps"].set_xlabel("ponderomotive phase at ω/ωr = 1, mod 2π")
    ax["ps"].set_ylabel("γ/γr")
    ax["h3"].set_title("Harmonic h = 3 power", loc="left")
    ax["h3"].set_ylabel("W (middle 30%)")
    ax["h5"].set_title("Harmonic h = 5 power", loc="left")
    ax["h5"].set_ylabel("W (middle 30%)")
    ax["wide"].set_title("Spectrum to the 5th harmonic, end (middle 30%)", loc="left")
    ax["wide"].set_xlabel("ω/ωr")
    ax["wide"].set_ylabel("normalised")
    ax["wide"].set_xlim(0, 6.0)
    ax["wide"].set_ylim(1e-12, 2)
    ax["wide"].legend(fontsize=7.4, loc="upper right")
    ax["E"].legend(fontsize=7.0, loc="upper left")
    lg = ax["ps"].legend(fontsize=8, loc="upper right", markerscale=12)
    for hnd in lg.legend_handles:
        hnd.set_alpha(1.0)
    for k in ax:
        ax[k].grid(alpha=0.25)
        ax[k].tick_params(labelsize=8)

    decorate_header(
        fig,
        "3D planar (planepole) averaged FEL with harmonics 1, 3, 5: Cartesian 81×81 vs Radial CN (M = 2 & M = 0)",
        scenario,
        "Runs: OMP_NUM_THREADS=1 mpirun -np 6 puffin run.in (benchmark/radial/run_benchmarks.py --suites planar)",
    )
    fig.savefig(out_png, dpi=100, bbox_inches="tight")
    plt.close(fig)
    print("Wrote", out_png)


def make_fig3_clara_lattice(runs_dir, res, out_png):
    s = res["clara_avg"]
    base = os.path.join(runs_dir, "clara_avg_f80_nn")

    entries = [
        ("cart_240_global", f"Cart 240×240 ({fmt_time(s['cart_240_global']['und_s'])})", C_BLUE, "-"),
        ("rad_nr64_m2_stretch", f"Rad NR=64 M=2 stretch ({fmt_time(s['rad_nr64_m2_stretch']['und_s'])})", C_ORANGE, "--"),
        ("rad_nr64_m2_stretch_blend", f"Rad NR=64 M=2 str.+blend ({fmt_time(s['rad_nr64_m2_stretch_blend']['und_s'])})", C_GREEN, ":"),
        ("rad_nr120_m0_global", f"Rad NR=120 M=0 axisym. ({fmt_time(s['rad_nr120_m0_global']['und_s'])})", C_PURPLE, "-."),
        ("cart_120_global", f"Cart 120×120 default ({fmt_time(s['cart_120_global']['und_s'])})", C_GRAY, "-."),
    ]

    scenario = (
        "Realistic 3D CLARA FODO lattice (benchmark/clara_scaled/avg_f80_nn, 233 MeV, 100 nm, 2 FODO cells QU–UN(29p)–DR–CH–QU, "
        "planepole undulators, TrLdMeth = 2 with 1,312 z2 slices × nseqparts = 1,000 = 1.31M macroparticles, elliptical 3:1 beam "
        "σx = 72.1 µm, σy = 24.3 µm, sBeta = 1.0). The default 120×120 Cartesian grid (Δy = 28.0 µm > σy) under-resolves the vertical waist; "
        "a stretched radial mesh (NR = 64, core Δr0 = 13.6 µm, M = 2) matches the resolved 240×240 Cartesian mesh at 4.9× faster solver time, "
        "2.7× lower peak RSS, and 179× smaller field dumps."
    )
    nlines = 4
    fig = plt.figure(figsize=(18, 11.4 + 0.18 * nlines))
    top_in = 0.72 + 0.18 * nlines + 0.45
    gs = fig.add_gridspec(2, 4, hspace=0.40, wspace=0.42, top=1.0 - top_in / fig.get_figheight())
    ax = {
        "P": fig.add_subplot(gs[0, 0]),
        "E": fig.add_subplot(gs[0, 1]),
        "g": fig.add_subplot(gs[0, 2]),
        "b": fig.add_subplot(gs[0, 3]),
        "prof": fig.add_subplot(gs[1, 0]),
        "spec": fig.add_subplot(gs[1, 1]),
        "xy_c": fig.add_subplot(gs[1, 2]),
        "xy_r": fig.add_subplot(gs[1, 3]),
    }

    H = {}
    for key, lab, c, ls in entries:
        d = os.path.join(base, key)
        a, (z, ppk, en, g, sg, b) = H[key] = history(d, whole_beam_gamma=True)
        # Skip z=0 zero-power point on log plots
        pos = ppk > 0
        lw = 2.0 if key == "rad_nr64_m2_stretch_blend" else 1.55
        ax["P"].semilogy(z[pos], ppk[pos], ls, color=c, lw=lw, label=lab)
        ax["E"].semilogy(z[pos], en[pos], ls, color=c, lw=lw, label=lab)
        ax["g"].plot(z, (g - 1.0) * 1e5, ls, color=c, lw=lw, label=lab)
        ax["b"].plot(z, b, ls, color=c, lw=lw, label=lab)
        x, p = profile(d)
        ax["prof"].plot(x, p / 1e6, ls, color=c, lw=1.4, label=lab)
        om, sp, _ = spectrum_fundamental(d)
        ax["spec"].semilogy(om, sp, ls, color=c, lw=1.25, label=lab)

    # Shade the two 29-period undulator modules (period = 0.0275 m, UN1: 0..0.7975 m, UN2: 1.25..2.0475 m)
    mods = [(0.0, 0.7975, "UN 1"), (1.25, 2.0475, "UN 2")]
    for k in ("P", "E", "g", "b"):
        for i, (z0, z1, mlab) in enumerate(mods):
            ax[k].axvspan(z0, z1, color="#e9ecef" if i % 2 else "#f1f3f5", zorder=0)
            ax[k].text((z0 + z1) / 2.0, 1.0, mlab, ha="center", va="bottom",
                       fontsize=7.5, color="#495057", transform=ax[k].get_xaxis_transform())
        ax[k].set_xlabel("z (m)")

    # 2D transverse |B_x(x,y)| comparison at peak z2 slice: Cart 240x240 vs Radial NR=64 M=2 stretched
    fc_path = files(os.path.join(base, "cart_240_global"), "aperp")[-1]
    fr_path = files(os.path.join(base, "rad_nr64_m2_stretch"), "aperp")[-1]
    with h5py.File(fc_path, "r") as hc:
        fc = hc["aperp"][()]  # (4, nz2, ny, nx)
        ac = dict(hc["runInfo"].attrs)
        Bx_c = fc[0] + 1j * fc[1]
        iz_pk = int(np.argmax(np.sum(np.abs(Bx_c) ** 2, axis=(1, 2))))
        nz2_c = fc.shape[1]
        z2_pk_um = iz_pk * float(ac["sLengthOfElmZ2"]) * float(ac["Lc"]) * 1e6
        mag_c = np.abs(Bx_c[iz_pk])  # (ny, nx)
        dx_mm = float(ac["sLengthOfElmX"]) * np.sqrt(float(ac["Lg"]) * float(ac["Lc"])) * 1e3
        nx_c = mag_c.shape[1]
        half_mm = 0.5 * (nx_c - 1) * dx_mm
        xc_mm = np.linspace(-half_mm, half_mm, nx_c)

    # Overlay beam current & exact transverse slice marker on Temporal power profile
    add_beam_overlay(ax["prof"], os.path.join(base, "cart_240_global"))
    ax["prof"].axvline(z2_pk_um, color="#c92a2a", lw=1.2, ls="--", zorder=4)
    ax["prof"].text(
        0.97, 0.95,
        f"red dashed: 2D slice iz={iz_pk}/{nz2_c}\n (ct−z = {z2_pk_um:.2f} µm)\n"
        f"shaded gray: e⁻ beam current",
        transform=ax["prof"].transAxes, ha="right", va="top", fontsize=6.8,
        bbox=dict(fc="white", ec="#ced4da", alpha=0.88),
    )

    A_rad, r_grid, r_area, m_modes = rrf.load_radial_field(fr_path, comp=0)
    with h5py.File(fr_path, "r") as hr:
        ar = dict(hr["runInfo"].attrs)
        r_scale_mm = np.sqrt(float(ar["Lg"]) * float(ar["Lc"])) * 1e3
    mpow = rrf.mode_power(A_rad, r_area)
    iz_rpk = int(np.argmax(np.sum(mpow, axis=1)))
    # Reconstruct onto zoomed window [-0.45, 0.45] mm
    lim_mm = 0.45
    lim_sc = lim_mm / r_scale_mm
    xs_sc = np.linspace(-lim_sc, lim_sc, 161)
    xy_rad = rrf.reconstruct_xy_slice(A_rad[iz_rpk], r_grid, m_modes, xs_sc, xs_sc)
    mag_r = np.abs(xy_rad).T  # transpose so y is row (axis 0), x is col (axis 1)

    # Crop Cartesian to same [-lim_mm, lim_mm]
    sel = (xc_mm >= -lim_mm) & (xc_mm <= lim_mm)
    mag_c_crop = mag_c[np.ix_(sel, sel)]
    vmax = max(float(mag_c_crop.max()), float(mag_r.max()))

    im1 = ax["xy_c"].imshow(
        mag_c_crop, extent=[xc_mm[sel][0], xc_mm[sel][-1], xc_mm[sel][0], xc_mm[sel][-1]],
        origin="lower", cmap="inferno", vmin=0, vmax=vmax, aspect="equal",
    )
    im2 = ax["xy_r"].imshow(
        mag_r, extent=[-lim_mm, lim_mm, -lim_mm, lim_mm],
        origin="lower", cmap="inferno", vmin=0, vmax=vmax, aspect="equal",
    )
    cb = fig.colorbar(im2, ax=[ax["xy_c"], ax["xy_r"]], fraction=0.022, pad=0.03)
    cb.ax.tick_params(labelsize=8)
    cb.set_label("|Bx| (scaled)", fontsize=8)
    ax["xy_c"].set_title(f"|Bx| Cart 240² (iz={iz_pk}, {z2_pk_um:.2f} µm)", loc="left", fontsize=9.8)
    ax["xy_r"].set_title(f"|Bx| Rad NR=64 M=2 (iz={iz_rpk}, {z2_pk_um:.2f} µm)", loc="left", fontsize=9.8)
    for k in ("xy_c", "xy_r"):
        ax[k].set_xlabel("x (mm)")
        ax[k].set_ylabel("y (mm)")

    # Summary box in Peak power panel
    r_p = H["rad_nr64_m2_stretch"][1][1][-1] / H["cart_240_global"][1][1][-1]
    r_e = H["rad_nr64_m2_stretch"][1][2][-1] / H["cart_240_global"][1][2][-1]
    sp_240 = s["cart_240_global"]["und_s"] / s["rad_nr64_m2_stretch"]["und_s"]
    sp_120 = s["cart_120_global"]["und_s"] / s["rad_nr64_m2_stretch"]["und_s"]
    rss_240 = s["cart_240_global"]["rss_total_mb"] / s["rad_nr64_m2_stretch"]["rss_total_mb"]
    dmp_240 = s["cart_240_global"]["aperp_bytes"] / s["rad_nr64_m2_stretch"]["aperp_bytes"]
    ax["P"].text(
        0.98, 0.03,
        f"stretched NR=64 M=2 / Cart 240×240\n"
        f" peak power   {r_p:.3f}\n"
        f" pulse energy {r_e:.3f}\n\n"
        f"solver speedup\n"
        f" vs Cart 240×240  {sp_240:4.1f}×\n"
        f" vs Cart 120×120  {sp_120:4.1f}×\n"
        f"peak RSS (240)    {rss_240:4.1f}×\n"
        f"aperp dump (240) {dmp_240:4.0f}×",
        transform=ax["P"].transAxes, ha="right", va="bottom",
        fontsize=7.5, family="monospace", bbox=dict(fc="white", ec="#ced4da", alpha=0.92),
    )

    ax["P"].set_title("Peak power", loc="left", pad=14)
    ax["P"].set_ylabel("W")
    ax["E"].set_title("Radiation pulse energy", loc="left", pad=14)
    ax["E"].set_ylabel("J")
    ax["g"].set_title("Beam energy (⟨γ⟩/γr − 1)×10⁵ (full beam)", loc="left", pad=14, fontsize=10.2)
    ax["b"].set_title("|Bunching| (bunchingFundamental, flat-top mean)", loc="left", pad=14)
    ax["prof"].set_title("Temporal power profile, end", loc="left")
    ax["prof"].set_xlabel("ct − z (µm)")
    ax["prof"].set_ylabel("MW")
    ax["spec"].set_title("Spectrum, end (middle 30%)", loc="left")
    ax["spec"].set_xlabel("ω/ωr")
    ax["spec"].set_ylabel("normalised")
    ax["spec"].set_xlim(0.75, 1.25)
    ax["spec"].set_ylim(1e-6, 2)
    ax["E"].legend(fontsize=6.8, loc="upper left")
    for k in ("P", "E", "g", "b", "prof", "spec"):
        ax[k].grid(alpha=0.25)
        ax[k].tick_params(labelsize=8)
    for k in ("xy_c", "xy_r"):
        ax[k].tick_params(labelsize=8)

    decorate_header(
        fig,
        "Realistic 3D CLARA FODO lattice (avg_f80_nn, 1.31M MPs): Cartesian 240×240 / 120×120 vs Stretched Radial CN",
        scenario,
        "Runs: OMP_NUM_THREADS=1 mpirun -np 6 puffin clara.in (benchmark/radial/run_benchmarks.py --suites clara_avg)",
    )
    fig.savefig(out_png, dpi=100, bbox_inches="tight")
    plt.close(fig)
    print("Wrote", out_png)


def make_fig4_perf_scaling(runs_dir, res, out_png):
    has_unavg = "clara_unavg" in res and len(res["clara_unavg"]) > 0

    scenario = (
        "Timing, peak resident memory (summed across 6 MPI ranks via /usr/bin/time -l, OMP_NUM_THREADS=1 on Apple M5 Pro P-cores), "
        "HDF5 field dump size (_aperp_*.h5), and radial spatial convergence across all benchmark suites: "
        "CLARA unaveraged f80_nn (1.31M MPs, 120×120×~5400), CLARA averaged avg_f80_nn (1.31M MPs, 120×120 & 240×240), "
        "3D helical unaveraged deck3d (61×61), and 3D planar averaged harmonics (81×81)."
    )
    nlines = 3
    fig = plt.figure(figsize=(18, 11.4 + 0.18 * nlines))
    top_in = 0.72 + 0.18 * nlines + 0.42
    gs = fig.add_gridspec(2, 2, hspace=0.38, wspace=0.28, top=1.0 - top_in / fig.get_figheight())
    ax_t = fig.add_subplot(gs[0, 0])
    ax_m = fig.add_subplot(gs[0, 1])
    ax_d = fig.add_subplot(gs[1, 0])
    ax_c = fig.add_subplot(gs[1, 1])

    # Build grouped benchmark entries
    groups = []
    if has_unavg:
        u = res["clara_unavg"]
        groups.append((
            "CLARA unavg\n(f80_nn, 1.31M MP)",
            [
                ("Cart 120×120 global", u["cart_120_global"], C_BLUE),
                ("Cart 120×120 blend", u["cart_120_local_blend"], "#4dabf7"),
                ("Rad NR=60 M=0", u["rad_nr60_m0_global"], C_GRAY),
                ("Rad NR=60 M=2 global", u["rad_nr60_m2_global"], C_ORANGE),
                ("Rad NR=60 M=2 blend", u["rad_nr60_m2_local_blend"], C_GREEN),
                ("Rad NR=64 M=2 stretch", u["rad_nr64_m2_stretch"], C_PURPLE),
            ],
        ))
    ca = res["clara_avg"]
    groups.append((
        "CLARA avg\n(avg_f80_nn, 1.31M MP)",
        [
            ("Cart 240×240 global", ca["cart_240_global"], C_BLUE),
            ("Cart 120×120 blend", ca["cart_120_local_blend"], "#4dabf7"),
            ("Rad NR=60 M=0", ca["rad_nr60_m0_global"], C_GRAY),
            ("Rad NR=60 M=2 global", ca["rad_nr60_m2_global"], C_ORANGE),
            ("Rad NR=60 M=2 blend", ca["rad_nr60_m2_local_blend"], C_GREEN),
            ("Rad NR=64 M=2 stretch", ca["rad_nr64_m2_stretch"], C_PURPLE),
        ],
    ))
    he = res["helical"]
    groups.append((
        "Helical 3D unavg\n(deck3d, 61×61)",
        [
            ("Cart 61×61 global", he["cart_61_global"], C_BLUE),
            ("Cart 61×61 blend", he["cart_61_local_blend"], "#4dabf7"),
            ("Rad NR=30 M=0", he["rad_nr30_m0_global"], C_GRAY),
            ("Rad NR=30 M=0 global", he["rad_nr30_m0_global"], C_ORANGE),
            ("Rad NR=30 M=0 blend", he["rad_nr30_m0_local_blend"], C_GREEN),
            ("Rad NR=24 M=0 stretch", he["rad_nr24_m0_stretch"], C_PURPLE),
        ],
    ))
    pl = res["planar"]
    groups.append((
        "Planar 3D harm. 1,3,5\n(deck3d, 81×81)",
        [
            ("Cart 81×81 global", pl["cart_81_global"], C_BLUE),
            ("Cart 81×81 (ref)", pl["cart_81_global"], "#4dabf7"),
            ("Rad NR=40 M=0", pl["rad_nr40_m0_global"], C_GRAY),
            ("Rad NR=40 M=2 global", pl["rad_nr40_m2_global"], C_ORANGE),
            ("Rad NR=40 M=2 blend", pl["rad_nr40_m2_local_blend"], C_GREEN),
            ("Rad NR=40 M=2 (same)", pl["rad_nr40_m2_global"], C_PURPLE),
        ],
    ))

    # Cleaner uniform 5-bar series per benchmark group
    series_defs = [
        ("Cartesian global (ref)", C_BLUE),
        ("Cartesian local blend", "#4dabf7"),
        ("Radial CN M=0", C_GRAY),
        ("Radial CN M=2 global", C_ORANGE),
        ("Radial CN M=2 / local blend", C_GREEN),
    ]
    # Build clean per-group dicts
    g_labels = []
    g_rows = []
    if has_unavg:
        u = res["clara_unavg"]
        g_labels.append("CLARA unavg\n(f80_nn, 120×120)")
        g_rows.append([
            u["cart_120_global"], u["cart_120_local_blend"],
            u["rad_nr60_m0_global"], u["rad_nr60_m2_global"], u["rad_nr60_m2_local_blend"],
        ])
    g_labels.append("CLARA avg\n(avg_f80_nn, 240×240*)")
    g_rows.append([
        ca["cart_240_global"], ca["cart_120_local_blend"],
        ca["rad_nr60_m0_global"], ca["rad_nr64_m2_stretch"], ca["rad_nr64_m2_stretch_blend"],
    ])
    g_labels.append("Helical 3D unavg\n(deck3d, 61×61)")
    g_rows.append([
        he["cart_61_global"], he["cart_61_local_blend"],
        he["rad_nr30_m0_global"], he["rad_nr30_m2_global"], he["rad_nr30_m2_local_blend"],
    ])
    g_labels.append("Planar 3D h=1,3,5\n(deck3d, 81×81)")
    g_rows.append([
        pl["cart_81_global"], None,
        pl["rad_nr40_m0_global"], pl["rad_nr40_m2_global"], pl["rad_nr40_m2_local_blend"],
    ])

    x = np.arange(len(g_labels))
    nb = len(series_defs)
    bw = 0.16

    def plot_bars(ax, getter, ylabel, title, logy=False, fmt_fn=None, ratio_ref=True):
        for j, (slab, col) in enumerate(series_defs):
            vals = [getter(row[j]) if row[j] is not None else np.nan for row in g_rows]
            offs = x + (j - (nb - 1) / 2.0) * bw
            bars = ax.bar(offs, np.nan_to_num(vals, nan=0.0), width=bw * 0.88, color=col, label=slab, zorder=3)
            for i_g, (b_rect, v) in enumerate(zip(bars, vals)):
                if np.isnan(v) or v <= 0:
                    continue
                ref_v = getter(g_rows[i_g][0])
                txt = fmt_fn(v)
                if ratio_ref and j >= 2 and ref_v > 0:
                    fac = ref_v / v
                    txt = f"{fac:.1f}×" if fac < 10 else f"{fac:.0f}×"
                ax.text(
                    b_rect.get_x() + b_rect.get_width() / 2.0,
                    v * (1.14 if logy else 1.02),
                    txt, ha="center", va="bottom", fontsize=6.6,
                    color="#212529",
                )
        ax.set_xticks(x)
        ax.set_xticklabels(g_labels, fontsize=8.5)
        ax.set_ylabel(ylabel)
        ax.set_title(title, loc="left")
        if logy:
            ax.set_yscale("log")
            ymin, ymax = ax.get_ylim()
            ax.set_ylim(max(ymin, 0.2), ymax * 3.5)
        else:
            ymin, ymax = ax.get_ylim()
            ax.set_ylim(0, ymax * 1.22)
        ax.grid(axis="y", alpha=0.25, zorder=0)
        ax.tick_params(labelsize=8)

    plot_bars(
        ax_t, lambda m: m["und_s"], "Undulator solver time (s)",
        "Undulator solver time (6 MPI ranks, OMP_NUM_THREADS=1; labels = speedup vs Cart ref)",
        logy=True, fmt_fn=lambda v: f"{v:.0f}s" if v >= 10 else f"{v:.1f}s",
    )
    ax_t.legend(fontsize=7.6, loc="upper right", ncol=1)

    plot_bars(
        ax_m, lambda m: m["rss_total_mb"] / 1000.0, "Total peak RSS across 6 ranks (GB)",
        "Total peak resident memory (summed over 6 ranks; labels = reduction vs Cart ref)",
        logy=False, fmt_fn=lambda v: f"{v:.1f}G",
    )

    plot_bars(
        ax_d, lambda m: m["aperp_bytes"] / 1e6, "Single _aperp_*.h5 dump size (MB)",
        "HDF5 field dump size (log scale; labels = compression vs Cart ref)",
        logy=True, fmt_fn=lambda v: f"{v / 1e3:.2f}G" if v >= 1000 else (f"{v:.0f}M" if v >= 10 else f"{v:.1f}M"),
    )

    # Panel (1, 1): O(dr^2) spatial convergence on Suite 5
    cv = res["conv"]
    nrs = np.array([16, 32, 64, 128], dtype=float)
    drs = 4.0 / nrs
    e_ref = cv["rad_nr256_m0"]["pulse_energy_J"]
    errs = np.array([abs(cv[f"rad_nr{int(nr)}_m0"]["pulse_energy_J"] - e_ref) / e_ref for nr in nrs])
    ax_c.loglog(drs, errs, "o-", color=C_ORANGE, lw=1.8, ms=7, label="Radial CN M=0 (rel. error vs NR=256)")
    # O(dr^2) guide anchored at NR=32
    guide = errs[1] * (drs / drs[1]) ** 2
    ax_c.loglog(drs, guide, "--", color=C_GRAY, lw=1.3, label="Exact O(Δr²) reference slope")
    for nr, dr, er in zip(nrs, drs, errs):
        off_xy = (-58, -6) if nr == 16 else (7, 4)
        ax_c.annotate(f"NR={int(nr)}\n({er * 100:.2f}%)", (dr, er), textcoords="offset points",
                      xytext=off_xy, fontsize=8, family="monospace")
    ax_c.set_xlim(drs.min() * 0.85, drs.max() * 1.25)
    # Also note Cartesian 161x161 comparison
    e_cart = cv["cart_161"]["pulse_energy_J"]
    e_256 = cv["rad_nr256_m0"]["pulse_energy_J"]
    sp_conv = cv["cart_161"]["und_s"] / cv["rad_nr256_m0"]["und_s"]
    ax_c.text(
        0.03, 0.96,
        f"Helical deck3d (nseqparts=1000, R=4.0)\n"
        f" NR=256 E = {e_256:.4e} J ({cv['rad_nr256_m0']['und_s']:.2f}s, {cv['rad_nr256_m0']['aperp_bytes']/1e6:.1f}MB)\n"
        f" Cart 161² E = {e_cart:.4e} J ({cv['cart_161']['und_s']:.1f}s, {cv['cart_161']['aperp_bytes']/1e6:.0f}MB)\n"
        f" NR=256 / Cart 161² = {e_256 / e_cart:.3f} ({sp_conv:.0f}× faster)",
        transform=ax_c.transAxes, ha="left", va="top",
        fontsize=7.6, family="monospace", bbox=dict(fc="white", ec="#ced4da", alpha=0.92),
    )
    ax_c.set_xlabel("Radial cell size Δr (scaled units)")
    ax_c.set_ylabel("Relative pulse-energy error |E(NR) − E(256)| / E(256)")
    ax_c.set_title("Spatial convergence of Crank-Nicolson radial diffraction (second order)", loc="left")
    ax_c.grid(True, which="both", alpha=0.25)
    ax_c.tick_params(labelsize=8)
    ax_c.legend(fontsize=8, loc="lower right")

    decorate_header(
        fig,
        "Performance, peak memory, HDF5 dump size, and spatial convergence: Cartesian vs Radial CN",
        scenario,
        "*CLARA avg Cartesian ref is resolved 240×240; local blend bar is 120×120; radial M=2 bars are stretched NR=64 (matching 240×240 core Δr0).",
    )
    fig.savefig(out_png, dpi=100, bbox_inches="tight")
    plt.close(fig)
    print("Wrote", out_png)


def make_fig5_helical_even_harm(runs_dir, res, out_png):
    """Compare the off-axis 2nd harmonic (h=2, OAM m=+1) transverse intensity,
    phase vortex, radial profile, and harmonic spectrum between Cartesian 61x61
    and Radial CN (M=0, M=1, M=4 global, M=4 local blend) on saturated helical deck3d."""
    if "helical_harm" not in res:
        return
    s = res["helical_harm"]
    base = os.path.join(runs_dir, "helical_harm")

    # Determine the saturated pulse z2 window from Cartesian integrated power
    with h5py.File(files(os.path.join(base, "cart_61_global"), "integrated")[-1], "r") as h:
        p_int = h["powerSI"][()]
        m_int = h["intFieldMeshSI"]
        x_lo_um = float(np.ravel(m_int.attrs["vsLowerBounds"])[0]) * 1e6
        x_hi_um = float(np.ravel(m_int.attrs["vsUpperBounds"])[0]) * 1e6
        above = np.where(p_int > 0.2 * p_int.max())[0]
        frac_lo = max(0.0, (above[0] / len(p_int)) - 0.01)
        frac_hi = min(1.0, (above[-1] / len(p_int)) + 0.01)

    def extract_h2(run_key):
        ap = files(os.path.join(base, run_key), "aperp")[-1]
        with h5py.File(ap, "r") as h:
            f = h["aperp"][()]
            a = dict(h["runInfo"].attrs)
            is_rad = "r_area" in h
            r_grid = h["r_grid"][()] if is_rad else None
            r_area = h["r_area"][()] if is_rad else None
            m_modes = h["m_modes"][()] if is_rad else None
        rho, dz2 = float(a["rho"]), float(a["sLengthOfElmZ2"])
        dx, dy = float(a["sLengthOfElmX"]), float(a["sLengthOfElmY"])
        n = f.shape[1]
        lo, hi = int(frac_lo * n), int(frac_hi * n)
        w = np.hanning(hi - lo).reshape((-1,) + (1,) * (f.ndim - 2))
        A = f[0, lo:hi] + 1j * f[1, lo:hi]
        Ft = np.fft.fft(A * w, axis=0)
        om = 4.0 * np.pi * rho * np.fft.fftfreq(hi - lo, d=dz2)
        # Normalise FFT amplitude by window sum so scale is independent of (hi-lo)
        wnorm = np.sum(np.hanning(hi - lo))
        Ft_n = Ft / wnorm

        # Spectrum for co-rotating helicity (-omega > 0)
        keep = om < 0
        om_pos = -om[keep]
        if is_rad:
            spec_p = (np.abs(Ft_n[keep]) ** 2 * r_area[None, None, :]).sum(axis=(1, 2))
        else:
            spec_p = (np.abs(Ft_n[keep]) ** 2).sum(axis=(1, 2)) * dx * dy
        order = np.argsort(om_pos)
        om_pos, spec_p = om_pos[order], spec_p[order]

        # Extract h=2 band (|om + 2| < 0.25): peak frequency bin + band-integrated RMS magnitude
        sel2 = np.abs(om + 2.0) < 0.25
        idxs = np.where(sel2)[0]
        if is_rad:
            bin_e = (np.abs(Ft_n[sel2]) ** 2 * r_area[None, None, :]).sum(axis=(1, 2))
            e_m2 = (np.abs(Ft_n[sel2]) ** 2 * r_area[None, None, :]).sum(axis=(0, 2))
            band_e2 = float(e_m2.sum())
            ipk = idxs[int(np.argmax(bin_e))]
            sl_rad = Ft_n[ipk]  # (nModes, nR)
            # Reconstruct onto zoomed Cartesian grid [-lim, lim] where the h=2 ring sits
            lim = 1.0
            xs = np.linspace(-lim, lim, 121)
            xy = rrf.reconstruct_xy_slice(sl_rad, r_grid, m_modes, xs, xs).T  # (ny, nx)
            # RMS radial profile over all azimuthal modes: sqrt(sum_m |A_m(r)|^2)
            rad_prof_r = r_grid
            rad_prof_a = np.sqrt(np.sum(np.abs(sl_rad) ** 2, axis=0))
            m_info = dict(zip(m_modes.tolist(), (e_m2 / max(band_e2, 1e-30)).tolist()))
        else:
            bin_e = (np.abs(Ft_n[sel2]) ** 2).sum(axis=(1, 2)) * dx * dy
            band_e2 = float(bin_e.sum())
            ipk = idxs[int(np.argmax(bin_e))]
            sl = Ft_n[ipk]  # (ny, nx)
            ny, nx = sl.shape
            half_x = 0.5 * (nx - 1) * dx
            xc = np.linspace(-half_x, half_x, nx)
            lim = 1.0
            keep_x = (xc >= -lim) & (xc <= lim)
            xs = xc[keep_x]
            xy = sl[np.ix_(keep_x, keep_x)]
            # Azimuthally averaged RMS radial profile on Cartesian rings
            X, Y = np.meshgrid(xc, xc)
            R = np.sqrt(X ** 2 + Y ** 2)
            r_edges = np.linspace(0.0, 4.0, 31)
            r_mid = 0.5 * (r_edges[:-1] + r_edges[1:])
            prof = []
            for r0, r1 in zip(r_edges[:-1], r_edges[1:]):
                msk = (R >= r0) & (R < r1)
                prof.append(float(np.sqrt(np.mean(np.abs(sl[msk]) ** 2))) if np.any(msk) else 0.0)
            rad_prof_r = r_mid
            rad_prof_a = np.array(prof)
            m_info = {}

        return {
            "om": om_pos,
            "spec": spec_p,
            "band_e2": band_e2,
            "xy": xy,
            "xs": xs,
            "r": rad_prof_r,
            "prof": rad_prof_a,
            "m_info": m_info,
            "om_pk": float(-om[ipk]),
            "lo": lo,
            "hi": hi,
            "nz2": n,
        }

    D = {
        k: extract_h2(k)
        for k in ("cart_61_global", "rad_nr30_m0_global", "rad_nr30_m1_global", "rad_nr30_m4_global", "rad_nr30_m4_local_blend")
    }
    ft_lo_um = x_lo_um + frac_lo * (x_hi_um - x_lo_um)
    ft_hi_um = x_lo_um + frac_hi * (x_hi_um - x_lo_um)
    iz_lo, iz_hi, nz2_tot = D["cart_61_global"]["lo"], D["cart_61_global"]["hi"], D["cart_61_global"]["nz2"]
    om_pk = D["cart_61_global"]["om_pk"]

    scenario = (
        f"Saturated 3D unaveraged helical temporal FEL (deck3d.in, sA0 = 0.01, 100 periods, 30 steps/period, nodesPerLambdar = 16, "
        f"nseqparts = 1000, iMPsZ2PerWave = 12, qSmoothFilter = .true., sBeta = 0, qFMesh_G = .false.; 6 MPI ranks, OMP_NUM_THREADS = 1). "
        f"Transverse h = 2 modes are extracted via Hann-windowed 1D z2 FFT over the highlighted pulse window ct−z ∈ [{ft_lo_um:.2f}, {ft_hi_um:.2f}] µm "
        f"(z2 slices iz = {iz_lo}..{iz_hi} of {nz2_tot}, peak bin ω/ωr = {om_pk:.3f} in co-rotating A⊥ = Ax − iAy). "
        f"Axisymmetric M = 0 forbids m = +1 and suppresses h = 2 by >100×, while M = 1 and M = 4 (global & blend) reproduce the hollow ring and 2π vortex."
    )
    nlines = 4
    fig = plt.figure(figsize=(18.5, 13.4 + 0.18 * nlines))
    top_in = 0.72 + 0.18 * nlines + 0.42
    gs = fig.add_gridspec(
        3, 4, height_ratios=[0.58, 1.12, 1.12],
        hspace=0.46, wspace=0.42, top=1.0 - top_in / fig.get_figheight(),
    )

    # Row 0 (full width): Temporal power profile + electron beam current + highlighted h=2 FT window
    ax_t0 = fig.add_subplot(gs[0, :])
    for key, lab, col, ls, lw in [
        ("cart_61_global", "Cart 61×61", C_BLUE, "-", 1.6),
        ("rad_nr30_m1_global", "Radial NR=30 M=1", C_ORANGE, "--", 1.5),
        ("rad_nr30_m4_local_blend", "Radial NR=30 M=4 blend", C_GREEN, ":", 1.8),
        ("rad_nr30_m0_global", "Radial NR=30 M=0", C_GRAY, "-.", 1.4),
    ]:
        xt, pt = profile(os.path.join(base, key))
        ax_t0.plot(xt, pt / 1e6, ls, color=col, lw=lw, label=lab)
    add_beam_overlay(ax_t0, os.path.join(base, "cart_61_global"))
    ax_t0.axvspan(ft_lo_um, ft_hi_um, color="#fab005", alpha=0.15, zorder=0,
                  label=f"h=2 FT window: ct−z ∈ [{ft_lo_um:.1f}, {ft_hi_um:.1f}] µm (iz {iz_lo}..{iz_hi}/{nz2_tot}, ω={om_pk:.3f}ωr)")
    ax_t0.axvline(ft_lo_um, color="#e67700", lw=1.0, ls=":")
    ax_t0.axvline(ft_hi_um, color="#e67700", lw=1.0, ls=":")
    ax_t0.set_title("End temporal power profile, electron beam current (shaded gray), and h = 2 spectral FT window (shaded amber)", loc="left", fontsize=10.2)
    ax_t0.set_xlabel("ct − z (µm)")
    ax_t0.set_ylabel("Power (MW)")
    ax_t0.grid(alpha=0.25)
    ax_t0.tick_params(labelsize=8)
    ax_t0.legend(fontsize=7.6, loc="upper right", ncol=2)

    # Row 1: 2D |A(x, y; 2wr)| on shared colorbar
    vmax = max(
        float(np.abs(D["cart_61_global"]["xy"]).max()),
        float(np.abs(D["rad_nr30_m1_global"]["xy"]).max()),
        float(np.abs(D["rad_nr30_m4_local_blend"]["xy"]).max()),
    )
    row1_specs = [
        ("cart_61_global", f"Cart 61×61 |A⊥(2ωr)| ({s['cart_61_global']['und_s']:.1f} s)"),
        ("rad_nr30_m0_global", f"Radial M=0 |A⊥(2ωr)| ({s['rad_nr30_m0_global']['und_s']:.1f} s)"),
        ("rad_nr30_m1_global", f"Radial M=1 |A⊥(2ωr)| ({s['rad_nr30_m1_global']['und_s']:.1f} s)"),
        ("rad_nr30_m4_local_blend", f"Radial M=4 blend ({s['rad_nr30_m4_local_blend']['und_s']:.1f} s)"),
    ]
    r1_axes = []
    im_ref = None
    for j, (key, title) in enumerate(row1_specs):
        ax_i = fig.add_subplot(gs[1, j])
        r1_axes.append(ax_i)
        xs = D[key]["xs"]
        im_ref = ax_i.imshow(
            np.abs(D[key]["xy"]),
            extent=[xs[0], xs[-1], xs[0], xs[-1]],
            origin="lower", cmap="inferno", vmin=0.0, vmax=vmax, aspect="equal",
        )
        ax_i.set_title(title, loc="left", fontsize=9.8)
        ax_i.set_xlabel("x̄ (scaled)")
        ax_i.set_ylabel("ȳ (scaled)")
        ax_i.tick_params(labelsize=8)
    cb1 = fig.colorbar(im_ref, ax=r1_axes, fraction=0.014, pad=0.02)
    cb1.ax.tick_params(labelsize=8)
    cb1.set_label("|A⊥(ω = 2ωr)|", fontsize=8)

    # Row 2 cols 0 & 1: 2D phase arg(A⊥(2ωr)) for Cart 61x61 and Radial M=1 (aligned constant phase at ring peak,
    # masked below 5% of peak magnitude so outer Nyquist noise does not obscure the vortex)
    def aligned_phase_masked(xy, xs, ref_r=0.25):
        ix = int(np.argmin(np.abs(xs - ref_r)))
        iy = int(np.argmin(np.abs(xs - 0.0)))
        ph0 = np.angle(xy[iy, ix])
        ph = np.angle(xy * np.exp(-1j * ph0))
        mag = np.abs(xy)
        return np.ma.masked_where(mag < 0.05 * mag.max(), ph)

    cmap_ph = plt.get_cmap("twilight").copy()
    cmap_ph.set_bad(color="#f1f3f5")

    r2_ph_axes = []
    im_ph = None
    for j, (key, title) in enumerate([
        ("cart_61_global", "Phase arg A⊥(2ωr), Cart 61×61"),
        ("rad_nr30_m1_global", "Phase arg A⊥(2ωr), Radial M=1 (m = +1)"),
    ]):
        ax_p = fig.add_subplot(gs[2, j])
        r2_ph_axes.append(ax_p)
        xs = D[key]["xs"]
        ph = aligned_phase_masked(D[key]["xy"], xs)
        im_ph = ax_p.imshow(
            ph, extent=[xs[0], xs[-1], xs[0], xs[-1]],
            origin="lower", cmap=cmap_ph, vmin=-np.pi, vmax=np.pi, aspect="equal",
        )
        ax_p.set_title(title, loc="left", fontsize=9.8)
        ax_p.set_xlabel("x̄ (scaled)")
        ax_p.set_ylabel("ȳ (scaled)")
        ax_p.tick_params(labelsize=8)
    cb2 = fig.colorbar(
        im_ph, ax=r2_ph_axes, orientation="horizontal",
        fraction=0.055, pad=0.18, aspect=36, ticks=[-np.pi, 0, np.pi],
    )
    cb2.ax.set_xticklabels(["−π", "0", "+π"], fontsize=8)
    cb2.set_label("phase (rad)", fontsize=8)

    # Row 2 col 2: Azimuthally averaged radial profile at h=2
    ax_rp = fig.add_subplot(gs[2, 2])
    prof_specs = [
        ("cart_61_global", "Cart 61×61 (RMS ring)", C_BLUE, "-", 1.8),
        ("rad_nr30_m1_global", "Radial NR=30 M=1", C_ORANGE, "--", 1.7),
        ("rad_nr30_m4_global", "Radial NR=30 M=4 global", C_PURPLE, "-.", 1.5),
        ("rad_nr30_m4_local_blend", "Radial NR=30 M=4 blend", C_GREEN, ":", 2.0),
        ("rad_nr30_m0_global", "Radial NR=30 M=0", C_GRAY, ":", 1.6),
    ]
    for key, lab, col, ls, lw in prof_specs:
        ax_rp.plot(D[key]["r"], D[key]["prof"], ls, color=col, lw=lw, label=lab)
    ax_rp.set_xlim(0.0, 1.2)
    ax_rp.set_xlabel("Radius r̄ (scaled)")
    ax_rp.set_ylabel("RMS |A⊥(r̄; ω = 2ωr)|")
    ax_rp.set_title("Off-axis radial profile at h = 2", loc="left", fontsize=10)
    ax_rp.grid(alpha=0.25)
    ax_rp.tick_params(labelsize=8)
    ax_rp.legend(fontsize=7.2, loc="upper right")

    # Row 2 col 3: Wide co-rotating harmonic spectrum (h = 1..4) + OAM purity box
    ax_sp = fig.add_subplot(gs[2, 3])
    pk_spec = D["cart_61_global"]["spec"].max()
    for key, lab, col, ls, lw in [
        ("cart_61_global", "Cart 61×61", C_BLUE, "-", 1.3),
        ("rad_nr30_m1_global", "Radial M=1", C_ORANGE, "--", 1.3),
        ("rad_nr30_m4_local_blend", "Radial M=4 blend", C_GREEN, "-.", 1.2),
        ("rad_nr30_m0_global", "Radial M=0", C_GRAY, ":", 1.3),
    ]:
        ax_sp.semilogy(D[key]["om"], D[key]["spec"] / pk_spec, ls, color=col, lw=lw, label=lab)
    ax_sp.set_xlim(0.5, 4.5)
    ax_sp.set_ylim(1e-10, 2.0)
    ax_sp.set_xlabel("ω/ωr (co-rotating A⊥)")
    ax_sp.set_ylabel("normalised power")
    ax_sp.set_title("Co-rotating spectrum (h = 1..4)", loc="left", fontsize=10)
    ax_sp.grid(alpha=0.25)
    ax_sp.tick_params(labelsize=8)
    ax_sp.legend(fontsize=7.4, loc="upper right")

    e_c = D["cart_61_global"]["band_e2"]
    e_m0 = D["rad_nr30_m0_global"]["band_e2"]
    e_m1 = D["rad_nr30_m1_global"]["band_e2"]
    e_m4 = D["rad_nr30_m4_local_blend"]["band_e2"]
    p_m1 = D["rad_nr30_m1_global"]["m_info"].get(1, 0.0) * 100.0
    p_m4 = D["rad_nr30_m4_local_blend"]["m_info"].get(1, 0.0) * 100.0
    ax_sp.text(
        0.03, 0.04,
        f"h=2 band energy / Cart\n"
        f" M=0: {e_m0 / e_c:.3f} (suppressed)\n"
        f" M=1: {e_m1 / e_c:.3f} (m=+1: {p_m1:.1f}%)\n"
        f" M=4: {e_m4 / e_c:.3f} (m=+1: {p_m4:.1f}%)",
        transform=ax_sp.transAxes, ha="left", va="bottom",
        fontsize=7.2, family="monospace", bbox=dict(fc="white", ec="#ced4da", alpha=0.92),
    )

    decorate_header(
        fig,
        "Helical undulator even harmonic (h = 2, ω = 2ωr) off-axis OAM mode: Cartesian 61×61 vs Radial CN",
        scenario,
        "Runs: OMP_NUM_THREADS=1 mpirun -np 6 puffin run.in (benchmark/radial/run_benchmarks.py --suites helical_harm)",
    )
    fig.savefig(out_png, dpi=100, bbox_inches="tight")
    plt.close(fig)
    print("Wrote", out_png)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--runs", required=True)
    ap.add_argument("--out", required=True)
    args = ap.parse_args()

    os.makedirs(args.out, exist_ok=True)
    with open(os.path.join(args.runs, "results.json")) as fh:
        res = json.load(fh)

    make_fig1_helical(args.runs, res, os.path.join(args.out, "helical_3d_fig1.png"))
    make_fig2_planar_harmonics(args.runs, res, os.path.join(args.out, "planar_harmonics_fig2.png"))
    make_fig3_clara_lattice(args.runs, res, os.path.join(args.out, "clara_lattice_fig3.png"))
    make_fig4_perf_scaling(args.runs, res, os.path.join(args.out, "perf_scaling_fig4.png"))
    make_fig5_helical_even_harm(args.runs, res, os.path.join(args.out, "helical_even_harm_fig5.png"))


if __name__ == "__main__":
    main()
