#!/usr/bin/env python3
"""Generate the scaled 3D CLARA benchmark decks from inputs/simple/3D/CLARA.

The decks are committed next to this script; re-run it only if the source deck
changes or a new variant is needed.  See README.md for what each deck is for.

  fN          every z2 length of the beam / N (sLenE, sSigmaE and the slice
              count in z2), field window = beam + 200 waves of runway behind
              it, first 2 lattice cells only, no intermediate dumps
  avg_fN      the same in period-averaged mode (qAveraged, lambdarPerCell = 1,
              2 steps per period in the main deck and the lattice UN lines)
  f80_nn,     f80 / avg_f80 with q_noise = .false., for deterministic
  avg_f80_nn  dev-vs-change comparisons (the default shot noise is seeded
              from the clock, so every run of a noisy deck is a different shot)
  f20_rw1200  f20 with 1200 waves of runway instead of 200 (isolates the cost
              of the empty field mesh behind the beam)
  full_avg    the unmodified full deck in averaged mode, dump cadence scaled
              from 30 to 2 steps per period (the unaveraged full deck is just
              inputs/simple/3D/CLARA itself)

The beam (105000/N z2 slices x nseqparts = 1000 Halton) is identical in the
averaged and unaveraged decks.

Usage:  ./make_decks.py [--out DIR]
"""
import argparse
import re
import shutil
from pathlib import Path

HERE = Path(__file__).resolve().parent
SRC = HERE.parent.parent / "inputs" / "simple" / "3D" / "CLARA"
LR = 3.3356409519815204e-16          # one resonant wavelength (100 nm) / c, in s
AVG_STEPS = 2
FACTORS = (80, 40, 20, 10, 5)


def sub(text, key, val):
    new, n = re.subn(rf"(^\s*{key}\s*=\s*)\S+", lambda m: m.group(1) + str(val),
                     text, flags=re.M)
    assert n >= 1, key
    return new


def averaged(main, latt, cadence_scale):
    main = sub(main, "stepsPerPeriod", AVG_STEPS)
    main = main.replace("&MDATA\n", "&MDATA\n qAveraged = .true.\n lambdarPerCell = 1.0\n", 1)
    for k in ("iWriteNthSteps", "iWriteIntNthSteps"):
        v = int(re.search(rf"^\s*{k}\s*=\s*(\d+)", main, re.M).group(1))
        main = sub(main, k, max(1, v * AVG_STEPS // 30) if cadence_scale else v)
    lines = []
    for line in latt.splitlines():
        if line.startswith("UN"):
            f = line.split()
            assert f[5] == "30", line
            f[5] = str(AVG_STEPS)
            line = "  ".join(f)
        lines.append(line)
    return main, "\n".join(lines) + "\n"


def noise_free(main):
    assert not re.search(r"^\s*q_noise\s*=", main, re.M)
    return main.replace("&MDATA\n", "&MDATA\n q_noise = .false.\n", 1)


def scaled(main0, beam0, inv, runway_waves=200):
    f = 1.0 / inv
    m = sub(main0, "sFModelLengthZ2", f"{1.75e-12 * f + runway_waves * LR:.6e}")
    m = sub(m, "iWriteNthSteps", 100000)
    m = sub(m, "iWriteIntNthSteps", 100000)
    b = beam0.replace("250E-15,", f"{250e-15 * f:.6e},", 1)
    b = b.replace("1.75E-12,", f"{1.75e-12 * f:.6e},", 1)
    b = b.replace("105000,", f"{105000 // inv},", 1)
    assert b.count(f"{105000 // inv},") == 1
    return m, b


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--out", type=Path, default=HERE, help="where to write the deck dirs")
    out = ap.parse_args().out

    main0 = (SRC / "clara.in").read_text()
    beam0 = (SRC / "beam_file.in").read_text()
    latt0 = (SRC / "clara.latt").read_text()
    assert "&MDATA\n" in main0

    def write(name, main, beam, latt):
        d = out / name
        d.mkdir(parents=True, exist_ok=True)
        (d / "clara.in").write_text(main)
        (d / "beam_file.in").write_text(beam)
        (d / "clara.latt").write_text(latt)
        shutil.copy2(SRC / "seed_file.in", d / "seed_file.in")

    # 2-cell lattice: the leading quad plus the first two UN..QU cells
    cells, n = [], 0
    for line in latt0.splitlines():
        if line.startswith("UN"):
            n += 1
        if n <= 2:
            cells.append(line)
    latt2 = "\n".join(cells) + "\n"

    for inv in FACTORS:
        m, b = scaled(main0, beam0, inv)
        am, al = averaged(m, latt2, False)
        write(f"f{inv}", m, b, latt2)
        write(f"avg_f{inv}", am, b, al)
        if inv == 80:
            write("f80_nn", noise_free(m), b, latt2)
            write("avg_f80_nn", noise_free(am), b, al)

    m, b = scaled(main0, beam0, 20, runway_waves=1200)
    write("f20_rw1200", m, b, latt2)

    am, al = averaged(main0, latt0, True)
    write("full_avg", am, beam0, al)
    print(f"wrote decks to {out}")


if __name__ == "__main__":
    main()
