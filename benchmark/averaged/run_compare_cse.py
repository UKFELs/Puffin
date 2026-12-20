#!/usr/bin/env python3
"""Run the averaged and unaveraged solvers on the two 1D CSE examples.

Usage:
  python3 run_compare_cse.py [--case 1|2 ...] [--plain NODES:STEPS ...]
                             [--avg CELLS:STEPS ...] [--quiet] [--reuse]
                             [--figures DIR]

  --case                which of the decks in
                        inputs/simple/1D/OptCommV165pp65-70  [default 1 2]
                          1  fig1: rho = 0.01, a 2 lc bunch, 8 periods
                          2  fig2: rho = 0.005, a 10 lc bunch, 240 periods
  --plain NODES:STEPS   unaveraged nodesPerLambdar : stepsPerPeriod, the
                        LAST being the reference for everything else
                                              [default 17:30 33:60 65:120]
  --avg CELLS:STEPS     averaged lambdarPerCell : stepsPerPeriod, the FIRST
                        being the one drawn   [default 1:2 0.5:30 0.25:30]
  --quiet               switch shot noise off, leaving only the CSE
  --reuse               keep run directories that already hold a finished run
  --figures DIR         also draw the comparison into DIR

Both decks are helical, cold, seedless, and have SQUARE bunch ends, so the
radiation starts from the coherent spontaneous emission of the ends.  The
decks themselves are read from inputs/ and only the mesh, steps, write
intervals and noise settings are changed.  They leave q_noise at its default,
on, and seed it from the clock; iRandSeed is fixed here and every run is on
one rank, so all runs start from the same beam, which is checked.

Energies are the integral of |A|^2 over z2.  "band" is the part between
0.5 and 1.5 of the resonant frequency, all that an envelope mesh of one
wavelength per cell can hold; "total" is every frequency the run's own mesh
resolves.  A square end radiates as much near zero frequency as at resonance,
so the two differ by a factor of two until the gain takes over, and only the
band column is like for like.  "overlap" is the normalised overlap of the
averaged envelopes with the unaveraged field demodulated over one wavelength.
It is given only for one-wavelength cells: a finer envelope mesh holds part of
the low-frequency emission, which the demodulated field does not.

Needs mpirun, numpy and h5py, and matplotlib for --figures.  PUFFIN overrides
the executable path.
"""

import argparse
import glob
import os
import re
import shutil
import subprocess
import sys

import h5py
import numpy as np

from run_compare import PUFFIN, sub

HERE = os.path.dirname(os.path.abspath(__file__))
DECKS = os.path.join(HERE, "..", "..", "inputs", "simple", "1D", "OptCommV165pp65-70")
TITLE = {1: "fig1: rho = 0.01, 2 $l_c$ bunch, 8 periods",
         2: "fig2: rho = 0.005, 10 $l_c$ bunch, 240 periods"}
PERIODS = {1: 8, 2: 240}
FIELD_PERIODS = {1: 1, 2: 10}      # /aperp writes, in undulator periods
BAND = np.linspace(0.5, 1.5, 401)  # w/wr


# --------------------------------------------------------------------- running

def run(case, averaged, mesh, steps, quiet, reuse):
    tag = "cse%d_%s%s_s%s%s" % (case, "avg_c" if averaged else "plain_n", mesh,
                                steps, "_quiet" if quiet else "")
    workdir = os.path.join(HERE, "run_" + tag)
    if reuse and os.path.isdir(workdir):
        ks = writes(workdir, "aperp")
        if ks and abs(Field(workdir, ks[-1]).periods - PERIODS[case]) < 1e-3:
            return workdir
    shutil.rmtree(workdir, ignore_errors=True)
    os.makedirs(workdir)

    src = os.path.join(DECKS, "fig%d" % case)
    for name in ("beam_file.in", "seed_file.in"):
        shutil.copy(os.path.join(src, name), workdir)
    with open(os.path.join(src, "f%dmain.in" % case)) as fh:
        deck = fh.read()
    deck = sub(deck, "stepsPerPeriod", steps)
    deck = sub(deck, "iWriteIntNthSteps", steps)
    deck = sub(deck, "iWriteNthSteps", FIELD_PERIODS[case] * int(steps))
    extra = " iRandSeed = 1\n q_noise = %s\n" % (".false." if quiet else ".true.")
    if averaged:
        extra += " qAveraged = .true.\n lambdarPerCell = %s\n" % mesh
    else:
        deck = sub(deck, "nodesPerLambdar", mesh)
    deck, n = re.subn(r"(?m)^\s*&MDATA\s*\n", lambda m: "&MDATA\n" + extra, deck)
    if n != 1:
        raise SystemExit("no &MDATA block in the fig%d deck" % case)
    with open(os.path.join(workdir, "run.in"), "w") as fh:
        fh.write(deck)

    proc = subprocess.run(["mpirun", "-np", "1", PUFFIN, "run.in"], cwd=workdir,
                          env=dict(os.environ, OMP_NUM_THREADS="1"),
                          stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    out = proc.stdout.decode(errors="replace")
    with open(os.path.join(workdir, "stdout.txt"), "w") as fh:
        fh.write(out)
#   Puffin exits 0 when it gives up rearranging its field, so check for that.
    if proc.returncode != 0 or "Tried rearranging" in out:
        sys.stderr.write(out[-2000:])
        raise SystemExit("puffin failed for %s" % tag)
    return workdir


# --------------------------------------------------------------------- reading

def writes(d, stem):
    return sorted(int(re.search(r"_(\d+)\.h5$", p).group(1))
                  for p in glob.glob(os.path.join(d, "run_%s_*.h5" % stem)))


def field_writes(d):
    """The /aperp writes with a field in them: not the first, which is zero, nor
    the second copy of the last, which Puffin writes again on finishing."""
    ks = writes(d, "aperp")[1:]
    if len(ks) > 1 and Field(d, ks[-1]).zbar - Field(d, ks[-2]).zbar < 1e-6:
        ks.pop()
    return ks


def electrons(d, k):
    """(macroparticles sorted on z2, zbar); columns x y z2 px py gamma weight."""
    with h5py.File(os.path.join(d, "run_electrons_%d.h5" % k), "r") as h:
        e = h["electrons"][:]
        return e[np.argsort(e[:, 2], kind="stable")], float(h["runInfo"].attrs["zbarTotal"])


class Field:
    """One /aperp write."""

    def __init__(self, d, k):
        with h5py.File(os.path.join(d, "run_aperp_%d.h5" % k), "r") as h:
            at = h["runInfo"].attrs
            raw = h["aperp"][:]
            self.averaged = int(at["qAveraged"]) == 1
            self.dz2 = float(at["sLengthOfElmZ2"])
            self.zbar = float(at["zbarTotal"])
            self.rho = float(at["rho"])
        self.periods = self.zbar / (4.0 * np.pi * self.rho)
        raw = raw.reshape(raw.shape[0], -1)
        self.comps = raw[0::2] + 1j * raw[1::2]
        self.z2 = np.arange(raw.shape[1]) * self.dz2
        self.intensity = (np.abs(self.comps) ** 2).sum(0)
        self.total = self.intensity.sum() * self.dz2

    def spectrum(self, f):
        """Spectral energy density at f = w/wr; its integral over f is the energy."""
        phase = self.z2 / (2.0 * self.rho)
        if self.averaged:
            E = np.exp(1j * np.outer(f - 1.0, phase))
            s = sum(np.abs(E @ a) ** 2 for a in self.comps)
        else:
#           Both helicities: +f and -f are the same physical frequency.
            E = np.exp(1j * np.outer(f, phase))
            s = np.abs(E @ self.comps[0]) ** 2 + np.abs(E.conj() @ self.comps[0]) ** 2
        return s * self.dz2 ** 2 / (4.0 * np.pi * self.rho)

    def band(self):
        return self.spectrum(BAND).sum() * (BAND[1] - BAND[0])

    def envelopes(self):
        """[B_x, B_y]; unaveraged, demodulated over exactly one wavelength."""
        if self.averaged:
            return self.comps
        n = int(round(4.0 * np.pi * self.rho / self.dz2))
        w = np.ones(n + 1)
        w[0] = w[-1] = 0.5
        carrier = np.exp(1j * self.z2 / (2.0 * self.rho))
        a = self.comps[0]                       # A_x - i A_y
        return np.array([np.sqrt(2.0) * np.convolve(c * carrier, w / n, "same")
                         for c in (a.real, -a.imag)])


def overlap(avg, plain):
    ep = plain.envelopes()
    ep = np.array([np.interp(avg.z2, plain.z2, c.real)
                   + 1j * np.interp(avg.z2, plain.z2, c.imag) for c in ep])
    return abs(np.vdot(ep, avg.comps)) / (np.linalg.norm(ep) * np.linalg.norm(avg.comps))


def history(d):
    """(zbar, band energy, total energy) over the /aperp writes."""
    fs = [Field(d, k) for k in field_writes(d)]
    return (np.array([f.zbar for f in fs]), np.array([f.band() for f in fs]),
            np.array([f.total for f in fs]))


# ------------------------------------------------------------------- reporting

def table(runs, ref):
    """runs: [(label, dir, one-wavelength averaged cells?)], ref a directory."""
    ks = field_writes(ref)
    show = ks[:: max(1, len(ks) // 8)]
    if ks[-1] not in show:
        show.append(ks[-1])
    print("  %-22s %7s %11s %9s %11s %9s %8s"
          % ("run", "zbar", "band", "/ref", "total", "/ref", "overlap"))
    for k in show:
        r = Field(ref, k)
        rb = r.band()
        for label, d, unit in runs:
            f = Field(d, k)
            if abs(f.zbar - r.zbar) > 1e-6 * r.zbar:
                raise SystemExit("write %d of %s is at another zbar" % (k, label))
            b = f.band()
            print("  %-22s %7.3f %11.4e %9.4f %11.4e %9.4f %8s"
                  % (label, f.zbar, b, b / rb, f.total, f.total / r.total,
                     "%.4f" % overlap(f, r) if unit else "-"))
        print()


def figures(case, ref, deck_mesh, avg, fine, outdir):
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt
    plt.rcParams.update({
        "font.size": 9, "axes.grid": True, "grid.color": "#e7e7e7",
        "axes.spines.top": False, "axes.spines.right": False,
        "axes.axisbelow": True, "legend.frameon": False, "legend.fontsize": 8,
        "axes.titlesize": 10, "axes.titlelocation": "left", "axes.titleweight": "bold"})
    cu, ca, cf = "#257de0", "#f47230", "#00b894"
    (avg_label, avg_dir), (ref_label, ref_dir) = avg, ref
    ks = field_writes(ref_dir)

    def pulse(ax, k, resolved=False):
        p, a = Field(ref_dir, k), Field(avg_dir, k)
        if resolved:
            ax.plot(p.z2, p.intensity, color="#b9b8b0", lw=0.8, label=ref_label + ", unfiltered")
        ax.plot(p.z2, (np.abs(p.envelopes()) ** 2).sum(0), color=cu, lw=2.6,
                label=ref_label + ", filtered around resonance")
        ax.plot(a.z2, a.intensity, color=ca, lw=1.4, marker="o" if resolved else None,
                ms=3.5, label=avg_label)
        ax.set(xlabel=r"$\bar z_2$", ylabel=r"$|A|^2$", ylim=(0, None),
               xlim=(0, 3.6 if case == 1 else 27),
               title=r"Radiation pulse, $\bar z$ = %.2f" % p.zbar)

    def spectra(ax, f):
        ax.semilogy(f, Field(ref_dir, ks[-1]).spectrum(f), color=cu, lw=2.6, label=ref_label)
        a = Field(avg_dir, ks[-1])
        half = 2.0 * np.pi * a.rho / a.dz2          # 1/(2 lambdarPerCell)
        m = np.abs(f - 1.0) <= half
        ax.semilogy(f[m], a.spectrum(f[m]), color=ca, lw=1.3, label=avg_label)
        ax.set(xlabel=r"$\omega/\omega_r$", ylabel="spectral energy density",
               title=r"Spectrum, $\bar z$ = %.2f" % a.zbar)
        ax.legend(loc="upper right")

    z, b, t = history(ref_dir)
    za, ba, _ = history(avg_dir)
    if case == 1:
        fig, ax = plt.subplots(1, 3, figsize=(14, 4.3), layout="constrained")
        pulse(ax[0], ks[-1], resolved=True)
        ax[0].legend(loc="upper center", bbox_to_anchor=(0.5, -0.16))
        spectra(ax[1], np.linspace(0.0, 2.5, 2501))
        ax[1].set_ylim(1e-9, 0.3)
        ax[2].plot(z, t, color=cu, ls="--", label=ref_label + ", unfiltered")
        ax[2].plot(z, b, color=cu, lw=2.6, label=ref_label + r", 0.5-1.5 $\omega_r$ only")
        ax[2].plot(za, ba, color=ca, marker="o", ms=4, label=avg_label)
        ax[2].set(xlabel=r"$\bar z$", ylabel=r"$\int|A|^2 d\bar z_2$", ylim=(0, None),
                  title="Field energy")
        ax[2].legend()
    else:
        fig, ax = plt.subplots(2, 3, figsize=(14, 8), layout="constrained")
        ax[0, 0].semilogy(z, b, color=cu, lw=2.8, label=ref_label)
        ax[0, 0].semilogy(za, ba, color=ca, lw=1.4, label=avg_label)
        ax[0, 0].set(xlabel=r"$\bar z$", ylabel=r"$\int|A|^2 d\bar z_2$",
                     title=r"Field energy, 0.5-1.5 $\omega_r$")
        ax[0, 0].legend()
        for (label, d), c, ls in ((avg, ca, "-"), (fine, cf, "-"), (deck_mesh, cu, "-")):
            ax[0, 1].plot(z, 100.0 * (history(d)[1] / b - 1.0), color=c, ls=ls, label=label)
        ax[0, 1].axhline(0.0, color="#666666", lw=1)
        ax[0, 1].set(xlabel=r"$\bar z$", ylabel="%", ylim=(-14, 1),
                     title="Field energy against " + ref_label)
        ax[0, 1].legend(loc="lower right")
        zk = np.array([Field(ref_dir, k).zbar for k in ks])
        for a, want in ((ax[0, 2], 5.0), (ax[1, 0], 9.4), (ax[1, 1], zk[-1])):
            pulse(a, ks[int(np.argmin(np.abs(zk - want)))])
        ax[0, 2].margins(y=0.3)
        ax[0, 2].autoscale(axis="y")
        ax[0, 2].set_ylim(0, None)
        ax[0, 2].legend(loc="upper right")
        spectra(ax[1, 2], np.linspace(0.9, 1.1, 801))
    fig.suptitle("OptCommV165pp65-70 " + TITLE[case], x=0.01, ha="left")
    fig.savefig(os.path.join(outdir, "cse_fig%d.png" % case), dpi=110)

    if case == 2:
        fig, ax = plt.subplots(1, 2, figsize=(12, 4.2), sharey=True, layout="constrained")
        ke = writes(ref_dir, "electrons")
        k = min(ke, key=lambda j: abs(electrons(ref_dir, j)[1] - 9.4))
        for a, (label, d), c in zip(ax, (ref, avg), (cu, ca)):
            e, zb = electrons(d, k)
            a.plot(e[:, 2], e[:, 5], ".", ms=2.5, color=c)
            a.set(xlabel=r"$\bar z_2$", title=r"%s, $\bar z$ = %.1f" % (label, zb))
        ax[0].set_ylabel(r"$\gamma/\gamma_r$")
        fig.savefig(os.path.join(outdir, "cse_fig2_phasespace.png"), dpi=110)


def mesh(text):
    parts = text.split(":")
    if len(parts) != 2:
        raise argparse.ArgumentTypeError("expected MESH:STEPS, not %r" % text)
    return tuple(parts)


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--case", type=int, nargs="+", choices=(1, 2), default=[1, 2])
    ap.add_argument("--plain", type=mesh, nargs="+",
                    default=[("17", "30"), ("33", "60"), ("65", "120")])
    ap.add_argument("--avg", type=mesh, nargs="+",
                    default=[("1", "2"), ("0.5", "30"), ("0.25", "30")])
    ap.add_argument("--quiet", action="store_true")
    ap.add_argument("--reuse", action="store_true")
    ap.add_argument("--figures", metavar="DIR")
    args = ap.parse_args()

    for case in args.case:
        plain = [("unaveraged %s:%s" % m, run(case, False, *m, args.quiet, args.reuse), False)
                 for m in args.plain]
        avg = [("averaged %s:%s" % m, run(case, True, *m, args.quiet, args.reuse),
                float(m[0]) == 1.0) for m in args.avg]
        ref = plain[-1]
        beam = electrons(ref[1], 0)[0]
        for label, d, _ in plain + avg:
            other = electrons(d, 0)[0]
            if other.shape != beam.shape or not np.array_equal(other, beam):
                raise SystemExit("%s starts from a different beam" % label)

        print("\n%s%s, against %s\n" % (TITLE[case].replace("$l_c$", "lc"),
                                        ", no shot noise" if args.quiet else "", ref[0]))
        table(plain[:-1] + avg, ref[1])
        if args.figures:
            os.makedirs(args.figures, exist_ok=True)
            figures(case, ref[:2], plain[0][:2], avg[0][:2], avg[-1][:2], args.figures)


if __name__ == "__main__":
    main()
