#!/usr/bin/env python3
"""Run timing, peak-RSS memory, I/O, and physics benchmarks comparing
Cartesian and Radial/Azimuthal-mode (qRadial) solvers in Puffin.

Always runs MPI jobs with OMP_NUM_THREADS=1 and measures per-rank peak RSS
via `/usr/bin/time -l` (macOS) or `/usr/bin/time -v` (Linux).

Usage:
  venv/bin/python benchmark/radial/run_benchmarks.py \
      --puffin build/puffin/puffin \
      --out /path/to/out_dir \
      --np 6 \
      --suites helical,planar,clara_avg,clara_unavg,conv
"""

import argparse
import glob
import json
import os
import platform
import re
import shutil
import subprocess
import time

import h5py
import numpy as np

REPO_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", ".."))
BENCH_AVG = os.path.join(REPO_ROOT, "benchmark", "averaged")
BENCH_CLARA = os.path.join(REPO_ROOT, "benchmark", "clara_scaled")


def parse_rss_bytes(stderr_text):
    """Extract per-rank peak RSS in bytes from `/usr/bin/time` output."""
    if platform.system() == "Darwin":
        vals = [int(x) for x in re.findall(r"(\d+)\s+maximum resident set size", stderr_text)]
    else:
        vals = [int(x) * 1024 for x in re.findall(r"Maximum resident set size \(kbytes\):\s*(\d+)", stderr_text)]
    return vals


def patch_file(path, replacements, extra_lines=""):
    with open(path, "r") as fh:
        txt = fh.read()
    for pat, rep in replacements:
        txt = re.sub(pat, rep, txt)
    if extra_lines:
        idx = txt.rfind("/")
        if idx < 0:
            raise RuntimeError(f"Could not find namelist terminator '/' in {path}")
        txt = txt[:idx] + "\n" + extra_lines.strip() + "\n/\n"
    with open(path, "w") as fh:
        fh.write(txt)


def copy_deck3d(dst, nseqparts=1000, imps_z2=8, seed_amp=None):
    os.makedirs(dst, exist_ok=True)
    shutil.copy2(os.path.join(BENCH_AVG, "deck3d.in"), os.path.join(dst, "run.in"))
    shutil.copy2(os.path.join(BENCH_AVG, "beam_file3d.in"), os.path.join(dst, "beam_file.in"))
    shutil.copy2(os.path.join(BENCH_AVG, "seed_file3d.in"), os.path.join(dst, "seed_file.in"))
    patch_file(
        os.path.join(dst, "beam_file.in"),
        [
            (r"nseqparts\s*=\s*\d+", f"nseqparts = {nseqparts}"),
            (r"iMPsZ2PerWave\s*=\s*\d+", f"iMPsZ2PerWave = {imps_z2}"),
        ],
    )
    if seed_amp is not None:
        patch_file(
            os.path.join(dst, "seed_file.in"),
            [
                (r"sA0_X\s*=\s*[0-9.E+-]+", f"sA0_X = {seed_amp}"),
                (r"sA0_Y\s*=\s*[0-9.E+-]+", f"sA0_Y = {seed_amp}"),
            ],
        )


def copy_clara(src_name, dst):
    os.makedirs(dst, exist_ok=True)
    src = os.path.join(BENCH_CLARA, src_name)
    for fn in os.listdir(src):
        fp = os.path.join(src, fn)
        if os.path.isfile(fp):
            shutil.copy2(fp, os.path.join(dst, fn))


def extract_end_metrics(run_dir):
    """Read final integrated power, pulse energy, bunching, and HDF5 dump sizes."""
    ints = sorted(
        glob.glob(os.path.join(run_dir, "*_integrated_*.h5")),
        key=lambda p: int(re.findall(r"_(\d+)\.h5$", p)[0]),
    )
    aperps = sorted(
        glob.glob(os.path.join(run_dir, "*_aperp_*.h5")),
        key=lambda p: int(re.findall(r"_(\d+)\.h5$", p)[0]),
    )
    out = {
        "n_integrated": len(ints),
        "n_aperp": len(aperps),
        "aperp_bytes": os.path.getsize(aperps[-1]) if aperps else 0,
        "aperp_total_bytes": sum(os.path.getsize(p) for p in aperps),
    }
    if ints:
        with h5py.File(ints[-1], "r") as h:
            a = dict(h["runInfo"].attrs)
            p = h["powerSI"][()]
            dz2_si = float(a["sLengthOfElmZ2"]) * float(a["Lc"]) / 299792458.0
            out["z_end_m"] = float(a["zTotal"])
            out["peak_power_W"] = float(np.max(p))
            out["pulse_energy_J"] = float(np.sum(p) * dz2_si)
            cur = h["beamCurrent"][()]
            occ = cur > 0.5 * cur.max()
            if np.any(occ):
                for key, name in [
                    ("mean_gamma", "meanGamma"),
                    ("mean_sigma_gamma", "meanSigmaGamma"),
                    ("bunching", "bunchingFundamental"),
                ]:
                    arr = h[name][()]
                    idx = np.round(np.linspace(0, len(occ) - 1, len(arr))).astype(int)
                    sel = arr[occ[idx]]
                    n = len(sel)
                    mid = sel[int(0.35 * n) : int(0.65 * n)] if n >= 3 else sel
                    val = np.mean(mid)
                    out[key] = float(abs(val) if name == "bunchingFundamental" else val)
    if aperps:
        with h5py.File(aperps[-1], "r") as h:
            out["aperp_shape"] = list(h["aperp"].shape)
            a = h["runInfo"].attrs
            geom = a.get("meshGeometry", b"")
            if isinstance(geom, bytes):
                geom = geom.decode("utf-8", errors="ignore")
            out["is_radial"] = (str(geom).strip() == "cylindrical") or ("m_modes" in h)
            if out["is_radial"] and "m_modes" in h:
                out["m_modes"] = [int(x) for x in h["m_modes"][()]]
                out["dr0"] = float(h["r_faces"][1] - h["r_faces"][0])
                out["r_max"] = float(h["r_faces"][-1])
    return out


def run_case(puffin, run_dir, deck_name, nprocs, reuse=False):
    meta_path = os.path.join(run_dir, "bench_meta.json")
    if reuse and os.path.exists(meta_path):
        with open(meta_path) as fh:
            meta = json.load(fh)
        print(
            f"  [reused] {os.path.basename(run_dir):26s} wall={meta['wall_s']:6.2f}s  "
            f"und={meta['und_s']:6.2f}s  rss={meta['rss_total_mb']:7.1f}MB  "
            f"aperp={meta['aperp_bytes']/1e6:7.2f}MB  E={meta.get('pulse_energy_J', 0):.3e}J",
            flush=True,
        )
        return meta

    time_flag = "-l" if platform.system() == "Darwin" else "-v"
    env = dict(os.environ, OMP_NUM_THREADS="1")
    cmd = ["mpirun", "-np", str(nprocs), "/usr/bin/time", time_flag, puffin, deck_name]
    t0 = time.perf_counter()
    res = subprocess.run(cmd, cwd=run_dir, env=env, capture_output=True, text=True)
    wall = time.perf_counter() - t0

    with open(os.path.join(run_dir, "stdout.txt"), "w") as fh:
        fh.write(f"# OMP_NUM_THREADS=1 mpirun -np {nprocs} {puffin} {deck_name}\n")
        fh.write(res.stdout)
    with open(os.path.join(run_dir, "stderr.txt"), "w") as fh:
        fh.write(res.stderr)

    if res.returncode != 0:
        print(f"  [FAILED] {run_dir} rc={res.returncode}", flush=True)
        print(res.stdout[-800:], flush=True)
        print(res.stderr[-800:], flush=True)
        raise RuntimeError(f"Puffin failed in {run_dir}")

    und_times = [float(x) for x in re.findall(r"Finished undulator module in\s+([0-9.E+-]+)", res.stdout)]
    rss_bytes = parse_rss_bytes(res.stderr)
    end_m = extract_end_metrics(run_dir)
    meta = {
        "name": os.path.basename(run_dir),
        "dir": run_dir,
        "deck": deck_name,
        "nprocs": nprocs,
        "wall_s": wall,
        "und_s": sum(und_times),
        "und_modules_s": und_times,
        "rss_per_rank_bytes": rss_bytes,
        "rss_total_mb": sum(rss_bytes) / 1e6,
        "rss_max_rank_mb": max(rss_bytes) / 1e6 if rss_bytes else 0.0,
        **end_m,
    }
    with open(meta_path, "w") as fh:
        json.dump(meta, fh, indent=2)

    print(
        f"  [done]   {meta['name']:26s} wall={meta['wall_s']:6.2f}s  und={meta['und_s']:6.2f}s  "
        f"rss={meta['rss_total_mb']:7.1f}MB (max_rk={meta['rss_max_rank_mb']:6.1f}MB)  "
        f"aperp={meta['aperp_bytes']/1e6:7.2f}MB  E={meta.get('pulse_energy_J', 0):.3e}J",
        flush=True,
    )
    return meta


def suite_helical(puffin, base_out, nprocs, reuse):
    print("\n=== Suite 1: 3D Helical Unaveraged Temporal FEL (deck3d, nseqparts=1000, 61x61 vs Radial NR=30) ===", flush=True)
    sdir = os.path.join(base_out, "helical_3d")
    common_rep = [
        (r"iWriteNthSteps\s*=\s*\d+", "iWriteNthSteps = 3600"),
        (r"iWriteIntNthSteps\s*=\s*\d+", "iWriteIntNthSteps = 120"),
        (r"sPEOut\s*=\s*[0-9.E+-]+", "sPEOut = 100.0"),
    ]
    hdr = " qFMesh_G = .false.\n qSmoothFilter = .true."
    cases = [
        ("cart_61_global",
         common_rep + [(r"iNumNodesX\s*=\s*\d+", "iNumNodesX = 61"), (r"iNumNodesY\s*=\s*\d+", "iNumNodesY = 61")],
         hdr),
        ("cart_61_local_blend",
         common_rep + [(r"iNumNodesX\s*=\s*\d+", "iNumNodesX = 61"), (r"iNumNodesY\s*=\s*\d+", "iNumNodesY = 61")],
         hdr + "\n qDiffLocal = .true.\n qDiffBlend = .true."),
        ("rad_nr30_m0_global",
         common_rep,
         hdr + "\n qRadial = .true.\n iNumNodesR = 30\n iMaxAzimMode = 0\n sFModelLengthR = 4.0\n iRadialBoundNodes = 8"),
        ("rad_nr30_m0_local_blend",
         common_rep,
         hdr + "\n qRadial = .true.\n iNumNodesR = 30\n iMaxAzimMode = 0\n sFModelLengthR = 4.0\n iRadialBoundNodes = 8\n qDiffLocal = .true.\n qDiffBlend = .true."),
        ("rad_nr30_m0_local_cut",
         common_rep,
         hdr + "\n qRadial = .true.\n iNumNodesR = 30\n iMaxAzimMode = 0\n sFModelLengthR = 4.0\n iRadialBoundNodes = 8\n qDiffLocal = .true.\n qDiffBlend = .false."),
        ("rad_nr24_m0_stretch",
         common_rep,
         hdr + "\n qRadial = .true.\n iNumNodesR = 24\n iMaxAzimMode = 0\n sFModelLengthR = 4.0\n sRadialStretch = 1.06\n iRadialCoreNodes = 14\n iRadialBoundNodes = 6"),
        ("rad_nr30_m2_global",
         common_rep,
         hdr + "\n qRadial = .true.\n iNumNodesR = 30\n iMaxAzimMode = 2\n sFModelLengthR = 4.0\n iRadialBoundNodes = 8"),
        ("rad_nr30_m2_local_blend",
         common_rep,
         hdr + "\n qRadial = .true.\n iNumNodesR = 30\n iMaxAzimMode = 2\n sFModelLengthR = 4.0\n iRadialBoundNodes = 8\n qDiffLocal = .true.\n qDiffBlend = .true."),
    ]
    out = {}
    for name, reps, extra in cases:
        d = os.path.join(sdir, name)
        if not (reuse and os.path.exists(os.path.join(d, "bench_meta.json"))):
            if os.path.exists(d):
                shutil.rmtree(d)
            copy_deck3d(d, nseqparts=1000, imps_z2=8)
            patch_file(os.path.join(d, "run.in"), reps, extra)
        out[name] = run_case(puffin, d, "run.in", nprocs, reuse=reuse)
    return out


def suite_planar(puffin, base_out, nprocs, reuse):
    print("\n=== Suite 2: 3D Planar Averaged FEL with Harmonics 1, 3, 5 (nseqparts=1000, iMPsZ2PerWave=12, 81x81 vs NR=40) ===", flush=True)
    sdir = os.path.join(base_out, "planar_harmonics")
    common_rep = [
        (r"zundType\s*=\s*'helical'", "zundType = 'planepole'"),
        (r"stepsPerPeriod\s*=\s*\d+", "stepsPerPeriod = 2"),
        (r"nPeriods\s*=\s*\d+", "nPeriods = 160"),
        (r"iWriteNthSteps\s*=\s*\d+", "iWriteNthSteps = 64"),
        (r"iWriteIntNthSteps\s*=\s*\d+", "iWriteIntNthSteps = 16"),
        (r"sPEOut\s*=\s*[0-9.E+-]+", "sPEOut = 100.0"),
    ]
    avg_hdr = " qFMesh_G = .false.\n qAveraged = .true.\n lambdarPerCell = 1.0\n avgHarmonics = 3, 5"
    cases = [
        ("cart_81_global",
         common_rep + [(r"iNumNodesX\s*=\s*\d+", "iNumNodesX = 81"), (r"iNumNodesY\s*=\s*\d+", "iNumNodesY = 81")],
         avg_hdr),
        ("rad_nr40_m2_global",
         common_rep,
         avg_hdr + "\n qRadial = .true.\n iNumNodesR = 40\n iMaxAzimMode = 2\n sFModelLengthR = 4.0\n iRadialBoundNodes = 10"),
        ("rad_nr40_m2_local_blend",
         common_rep,
         avg_hdr + "\n qSmoothFilter = .true.\n qRadial = .true.\n iNumNodesR = 40\n iMaxAzimMode = 2\n sFModelLengthR = 4.0\n iRadialBoundNodes = 10\n qDiffLocal = .true.\n qDiffBlend = .true."),
        ("rad_nr40_m0_global",
         common_rep,
         avg_hdr + "\n qRadial = .true.\n iNumNodesR = 40\n iMaxAzimMode = 0\n sFModelLengthR = 4.0\n iRadialBoundNodes = 10"),
    ]
    out = {}
    for name, reps, extra in cases:
        d = os.path.join(sdir, name)
        if not (reuse and os.path.exists(os.path.join(d, "bench_meta.json"))):
            if os.path.exists(d):
                shutil.rmtree(d)
            copy_deck3d(d, nseqparts=1000, imps_z2=12)
            patch_file(os.path.join(d, "run.in"), reps, extra)
        out[name] = run_case(puffin, d, "run.in", nprocs, reuse=reuse)
    return out


def suite_clara_avg(puffin, base_out, nprocs, reuse):
    print("\n=== Suite 3: CLARA Scaled Averaged FODO Lattice (avg_f80_nn, 1.31M MPs, 120x120 & 240x240 vs Radial) ===", flush=True)
    sdir = os.path.join(base_out, "clara_avg_f80_nn")
    R_CLARA = "0.0016677689533916075"
    hist_rep = [(r"iWriteIntNthSteps\s*=\s*\d+", "iWriteIntNthSteps = 4")]
    c240_rep = hist_rep + [
        (r"iNumNodesX\s*=\s*\d+", "iNumNodesX = 240"),
        (r"iNumNodesY\s*=\s*\d+", "iNumNodesY = 240"),
        (r"iRedNodesX\s*=\s*\d+", "iRedNodesX = 41"),
        (r"iRedNodesY\s*=\s*\d+", "iRedNodesY = 41"),
    ]
    cases = [
        ("cart_120_global", hist_rep, ""),
        ("cart_120_local_blend", hist_rep, " qSmoothFilter = .true.\n qDiffLocal = .true.\n qDiffBlend = .true."),
        ("cart_240_global", c240_rep, ""),
        ("rad_nr60_m0_global", hist_rep,
         f" qRadial = .true.\n iNumNodesR = 60\n iMaxAzimMode = 0\n sFModelLengthR = {R_CLARA}\n iRadialBoundNodes = 16"),
        ("rad_nr60_m0_local_blend", hist_rep,
         f" qSmoothFilter = .true.\n qRadial = .true.\n iNumNodesR = 60\n iMaxAzimMode = 0\n sFModelLengthR = {R_CLARA}\n iRadialBoundNodes = 16\n qDiffLocal = .true.\n qDiffBlend = .true."),
        ("rad_nr60_m2_global", hist_rep,
         f" qRadial = .true.\n iNumNodesR = 60\n iMaxAzimMode = 2\n sFModelLengthR = {R_CLARA}\n iRadialBoundNodes = 16"),
        ("rad_nr60_m2_local_blend", hist_rep,
         f" qSmoothFilter = .true.\n qRadial = .true.\n iNumNodesR = 60\n iMaxAzimMode = 2\n sFModelLengthR = {R_CLARA}\n iRadialBoundNodes = 16\n qDiffLocal = .true.\n qDiffBlend = .true."),
        ("rad_nr60_m2_local_cut", hist_rep,
         f" qSmoothFilter = .true.\n qRadial = .true.\n iNumNodesR = 60\n iMaxAzimMode = 2\n sFModelLengthR = {R_CLARA}\n iRadialBoundNodes = 16\n qDiffLocal = .true.\n qDiffBlend = .false."),
        ("rad_nr64_m2_stretch", hist_rep,
         f" qRadial = .true.\n iNumNodesR = 64\n iMaxAzimMode = 2\n sFModelLengthR = {R_CLARA}\n sRadialStretch = 1.04\n iRadialCoreNodes = 24\n iRadialBoundNodes = 12"),
        ("rad_nr64_m2_stretch_blend", hist_rep,
         f" qSmoothFilter = .true.\n qRadial = .true.\n iNumNodesR = 64\n iMaxAzimMode = 2\n sFModelLengthR = {R_CLARA}\n sRadialStretch = 1.04\n iRadialCoreNodes = 24\n iRadialBoundNodes = 12\n qDiffLocal = .true.\n qDiffBlend = .true."),
        ("rad_nr120_m2_global", hist_rep,
         f" qRadial = .true.\n iNumNodesR = 120\n iMaxAzimMode = 2\n sFModelLengthR = {R_CLARA}\n iRadialBoundNodes = 32"),
        ("rad_nr120_m0_global", hist_rep,
         f" qRadial = .true.\n iNumNodesR = 120\n iMaxAzimMode = 0\n sFModelLengthR = {R_CLARA}\n iRadialBoundNodes = 32"),
    ]
    out = {}
    for name, reps, extra in cases:
        d = os.path.join(sdir, name)
        if not (reuse and os.path.exists(os.path.join(d, "bench_meta.json"))):
            if os.path.exists(d):
                shutil.rmtree(d)
            copy_clara("avg_f80_nn", d)
            patch_file(os.path.join(d, "clara.in"), reps, extra)
        out[name] = run_case(puffin, d, "clara.in", nprocs, reuse=reuse)
    return out


def suite_clara_unavg(puffin, base_out, nprocs, reuse):
    print("\n=== Suite 4: CLARA Scaled Unaveraged FODO Lattice (f80_nn, 1.31M MPs, 120x120x~5400 vs Radial) ===", flush=True)
    sdir = os.path.join(base_out, "clara_f80_nn")
    R_CLARA = "0.0016677689533916075"
    cases = [
        ("cart_120_global", [], " qSmoothFilter = .true."),
        ("cart_120_local_blend", [], " qSmoothFilter = .true.\n qDiffLocal = .true.\n qDiffBlend = .true."),
        ("rad_nr60_m0_global", [],
         f" qSmoothFilter = .true.\n qRadial = .true.\n iNumNodesR = 60\n iMaxAzimMode = 0\n sFModelLengthR = {R_CLARA}\n iRadialBoundNodes = 16"),
        ("rad_nr60_m2_global", [],
         f" qSmoothFilter = .true.\n qRadial = .true.\n iNumNodesR = 60\n iMaxAzimMode = 2\n sFModelLengthR = {R_CLARA}\n iRadialBoundNodes = 16"),
        ("rad_nr60_m2_local_blend", [],
         f" qSmoothFilter = .true.\n qRadial = .true.\n iNumNodesR = 60\n iMaxAzimMode = 2\n sFModelLengthR = {R_CLARA}\n iRadialBoundNodes = 16\n qDiffLocal = .true.\n qDiffBlend = .true."),
        ("rad_nr64_m2_stretch", [],
         f" qSmoothFilter = .true.\n qRadial = .true.\n iNumNodesR = 64\n iMaxAzimMode = 2\n sFModelLengthR = {R_CLARA}\n sRadialStretch = 1.04\n iRadialCoreNodes = 24\n iRadialBoundNodes = 12"),
    ]
    out = {}
    for name, reps, extra in cases:
        d = os.path.join(sdir, name)
        if not (reuse and os.path.exists(os.path.join(d, "bench_meta.json"))):
            if os.path.exists(d):
                shutil.rmtree(d)
            copy_clara("f80_nn", d)
            patch_file(os.path.join(d, "clara.in"), reps, extra)
        out[name] = run_case(puffin, d, "clara.in", nprocs, reuse=reuse)
    return out


def suite_conv(puffin, base_out, nprocs, reuse):
    print("\n=== Suite 5: Radial Spatial Convergence Sweep (NR = 16, 32, 64, 128 on Helical deck3d, nseqparts=1000, qFMesh_G=.false.) ===", flush=True)
    sdir = os.path.join(base_out, "radial_conv")
    common_rep = [
        (r"stepsPerPeriod\s*=\s*\d+", "stepsPerPeriod = 2"),
        (r"nPeriods\s*=\s*\d+", "nPeriods = 120"),
        (r"iWriteNthSteps\s*=\s*\d+", "iWriteNthSteps = 100000"),
        (r"iWriteIntNthSteps\s*=\s*\d+", "iWriteIntNthSteps = 100000"),
        (r"sPEOut\s*=\s*[0-9.E+-]+", "sPEOut = 0.0"),
    ]
    avg_hdr = " qFMesh_G = .false.\n qAveraged = .true.\n lambdarPerCell = 1.0"
    out = {}
    d_ref = os.path.join(sdir, "cart_161")
    if not (reuse and os.path.exists(os.path.join(d_ref, "bench_meta.json"))):
        if os.path.exists(d_ref):
            shutil.rmtree(d_ref)
        copy_deck3d(d_ref, nseqparts=1000, imps_z2=8)
        patch_file(
            os.path.join(d_ref, "run.in"),
            common_rep + [(r"iNumNodesX\s*=\s*\d+", "iNumNodesX = 161"), (r"iNumNodesY\s*=\s*\d+", "iNumNodesY = 161")],
            avg_hdr,
        )
    out["cart_161"] = run_case(puffin, d_ref, "run.in", nprocs, reuse=reuse)

    for nr in (16, 32, 64, 128, 256):
        name = f"rad_nr{nr}_m0"
        d = os.path.join(sdir, name)
        nbound = max(4, nr // 4)
        if not (reuse and os.path.exists(os.path.join(d, "bench_meta.json"))):
            if os.path.exists(d):
                shutil.rmtree(d)
            copy_deck3d(d, nseqparts=1000, imps_z2=8)
            patch_file(
                os.path.join(d, "run.in"),
                common_rep,
                avg_hdr + f"\n qRadial = .true.\n iNumNodesR = {nr}\n iMaxAzimMode = 0\n sFModelLengthR = 4.0\n iRadialBoundNodes = {nbound}",
            )
        out[name] = run_case(puffin, d, "run.in", nprocs, reuse=reuse)
    return out


def suite_helical_harm(puffin, base_out, nprocs, reuse):
    print("\n=== Suite 6: Saturated 3D Helical Unaveraged Even Harmonics (h=2, h=4 OAM off-axis modes, nseqparts=1000) ===", flush=True)
    sdir = os.path.join(base_out, "helical_harm")
    common_rep = [
        (r"nodesPerLambdar\s*=\s*\d+", "nodesPerLambdar = 16"),
        (r"nPeriods\s*=\s*\d+", "nPeriods = 100"),
        (r"iWriteNthSteps\s*=\s*\d+", "iWriteNthSteps = 3000"),
        (r"iWriteIntNthSteps\s*=\s*\d+", "iWriteIntNthSteps = 100"),
        (r"sPEOut\s*=\s*[0-9.E+-]+", "sPEOut = 0.0"),
    ]
    hdr = " qFMesh_G = .false.\n qSmoothFilter = .true."
    cases = [
        ("cart_61_global",
         common_rep + [(r"iNumNodesX\s*=\s*\d+", "iNumNodesX = 61"), (r"iNumNodesY\s*=\s*\d+", "iNumNodesY = 61")],
         hdr),
        ("rad_nr30_m0_global",
         common_rep,
         hdr + "\n qRadial = .true.\n iNumNodesR = 30\n iMaxAzimMode = 0\n sFModelLengthR = 4.0\n iRadialBoundNodes = 8"),
        ("rad_nr30_m1_global",
         common_rep,
         hdr + "\n qRadial = .true.\n iNumNodesR = 30\n iMaxAzimMode = 1\n sFModelLengthR = 4.0\n iRadialBoundNodes = 8"),
        ("rad_nr30_m4_global",
         common_rep,
         hdr + "\n qRadial = .true.\n iNumNodesR = 30\n iMaxAzimMode = 4\n sFModelLengthR = 4.0\n iRadialBoundNodes = 8"),
        ("rad_nr30_m4_local_blend",
         common_rep,
         hdr + "\n qRadial = .true.\n iNumNodesR = 30\n iMaxAzimMode = 4\n sFModelLengthR = 4.0\n iRadialBoundNodes = 8\n qDiffLocal = .true.\n qDiffBlend = .true."),
    ]
    out = {}
    for name, reps, extra in cases:
        d = os.path.join(sdir, name)
        if not (reuse and os.path.exists(os.path.join(d, "bench_meta.json"))):
            if os.path.exists(d):
                shutil.rmtree(d)
            copy_deck3d(d, nseqparts=1000, imps_z2=12, seed_amp=0.01)
            patch_file(os.path.join(d, "run.in"), reps, extra)
        out[name] = run_case(puffin, d, "run.in", nprocs, reuse=reuse)
    return out


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--puffin", required=True)
    ap.add_argument("--out", required=True)
    ap.add_argument("--np", type=int, default=6)
    ap.add_argument("--suites", default="helical,planar,clara_avg,clara_unavg,conv,helical_harm")
    ap.add_argument("--reuse", action="store_true")
    args = ap.parse_args()

    puffin = os.path.abspath(args.puffin)
    base_out = os.path.abspath(args.out)
    os.makedirs(base_out, exist_ok=True)

    suites = [s.strip() for s in args.suites.split(",") if s.strip()]
    results_path = os.path.join(base_out, "results.json")
    results = {}
    if os.path.exists(results_path):
        with open(results_path) as fh:
            results = json.load(fh)

    dispatch = {
        "helical": suite_helical,
        "planar": suite_planar,
        "clara_avg": suite_clara_avg,
        "clara_unavg": suite_clara_unavg,
        "conv": suite_conv,
        "helical_harm": suite_helical_harm,
    }
    for s in suites:
        if s not in dispatch:
            raise SystemExit(f"Unknown suite: {s}")
        results[s] = dispatch[s](puffin, base_out, args.np, args.reuse)
        with open(results_path, "w") as fh:
            json.dump(results, fh, indent=2)

    print(f"\nSaved benchmark summary to {results_path}", flush=True)


if __name__ == "__main__":
    main()
