# Period-Averaged Mode — Programme of Work

## Overview

The period-averaged (SVEA) solver mode, `qAveraged`, stores the radiation as a slowly
varying envelope about the resonant carrier and averages the electron equations over an
undulator period. It exists to make runs cheap where averaging is valid: on the 1D
validation deck it is 9.3x faster than the unaveraged solver at its own settings, and on
the 3D one 17x — rising to 126x against the mesh the unaveraged solver actually needs to
converge. In both cases it is also closer to the converged answer than the unaveraged
solver is at its own defaults.

**Status: experimental.** It is validated against the unaveraged solver only for the
cases in `benchmark/averaged/README.md`, its inputs and outputs may still change, and
every averaged run prints a warning saying so (`chkAveraged`). The docs and READMEs say
the same.

**Current state:** 1D and 3D, any undulator and seed polarisation (W3b, #146), per-particle
detuned-lattice / taper coupling (#149), odd-harmonic bands (W3c, #148), per-band power
diagnostics (#176), 3D harmonic-band diffraction e2e tests (#177), and first-order 3D
even-harmonic bands (#179, #181) are all merged into `dev`. The default (unaveraged) path
stays bit-exact throughout.

**Governing constraint:** this is a *mode*, never a replacement. The unaveraged solver is
Puffin's reason to exist; every change here must leave it bit-exact.

Design notes live in `puffin/lib/undulator/averaging.f90` and the "Period-Averaged Mode"
section of `doc/manual.tex`. The accuracy map and its harness are in `benchmark/averaged/`.

---

## Status summary

| # | Workstream | Status | Depends on | Issue / PR |
|---|------------|--------|-----------|-------|
| W1 | Land the 1D mode on `dev` | **Done** — merged in #131 | — | #131 |
| W2 | 3D | **Done** — merged in #134; validated against unaveraged | W1 ✅ | #134 |
| W3a | Polarisation field grids, planar + helical only | **Done** — merged in #139 (`tFieldValues`, `nComp = 2`) | #107 ✅ | #139 |
| W3b | General polarisation coupling (elliptical) | **Done** — merged in #146, validated 1D + 3D | W3a ✅ | #146 |
| W3c | Odd-harmonic bands (`avgHarmonics`) | **Done** — merged in #148; 3rd validated to 0.6% in 1D, 5th 17% low and not understood; 3D diffraction e2e in #177 | W3b ✅ | #129 ✅, #148, #177 |
| W3d | 3D even harmonics & band descriptor | **Part B done** — `tAvgBand` descriptor (#166), first-order 3D even harmonics (#179, #181), B5 decision to stay at first order. **Parts A3 & C open** (real-valued carrier, per-band z2 sampling) | W3c ✅ | #155, #178 |
| W4 | Compatibility: periodic mesh, lattices, detuning/tapers, restart | **Done** — guards in (#134), detuned/taper per-particle `xi/p2` in #149; one `dev` bug left open (#132) | — | #149, #132 |
| W5 | Diagnostics, dump metadata and viz tools | **Done** — metadata & viz (#134), per-band power datasets & viz (#176), phase-wrap fix (#182), double-precision 3D power (#186), handedness pinned to the undulator field (#187) | — | #176, #186, #187 |
| W6 | Finish the accuracy map | Partly done — 1D planar and helical SASE validated (#141 fixed in #193), harmonic back-action measured (negligible), 1D CSE in open PR #163; rho scan (#130), A-term, 5th-harmonic gap, and 3D SASE left | — | #130, #141 ✅, PR #163 |
| W7 | Housekeeping: buffer bug, benchmarks, defaults | Mostly done — scaled 3D averaged decks (#162), `calcBuff` recovery & non-zero exit (#188), z2 mesh validation (#191), and automatic `qDiffLocal` halo (#192) merged; `NBZ2_G` (with #172) and a quick averaged benchmark remain open | — | #128 ✅, #140 ✅, #168 ✅, #172 |

Raised by this work:

| what | where | status / owner |
|---|---|---|
| Periodic meshes with under 2 active nodes per rank fail, and corrupt `/power`, in both solver modes; temporal meshes are exact | W4 | `dev` — open as #132 |
| `NBZ2_G` sizes the z2 absorbing boundary in nodes, not length | W2, W7 | open (with W7 / #172) |
| `calcBuff` short-buffer failure & failed field rearrangement exiting with status 0 | W7 | **fixed** on `dev` in PR #188 (#128) |
| On more than one rank, the first RK4 stage after a field redistribution or a diffraction step read a zero or out-of-date copy of the neighbour's nodes, so results depended on the layout (`~1e-8` to `1e-6` in field over the e2e decks) | W7 | **fixed** on `fix/issue-189-redist-drift` (#189) — buffer exchanged in `outer2InnerEnv`; 1 to 4 ranks now agree to round-off; default-suite multi-rank goldens regenerated, `shcse_big` / `clara_full` pending under #170 |
| `compare_sase.py` fitted the gain length to total power, which in an unaveraged helical run includes a near-DC field at the bunch ends: read 5-6% long at every mesh | W6 / #141 | **fixed** on `dev` in PR #193 — fitted in band |
| `shuntBeam` places the beam a tenth of a *field* cell from the mesh start, so the same beam sits at a different z2 origin in the two modes | W6 | benign; documented in `compare_sase.py` |
| Planar and elliptical Bessel factor evaluated for the carrier: radiation at a red-detuned module's own resonance f was under-coupled (needs JJ(f xi)) | W4, W6 | **fixed** in #149 — `xi_j / p2_j`; planar and elliptical goldens regenerated |
| With no lattice file `zundtype_arr(1)` is never set, so `initUndulator` makes `zUndType_G` 32 NULs and the main-input type runs as `'puffin'` with fx, fy | — | **fixed** on `dev` in PR #183 (#150) |
| `plotPolarization` reflected negative phases instead of wrapping | W5 | **fixed** on `dev` in PR #182 (#142) |
| `m_trapz` / `m_trapz2D` in `av_write.f90` used single-precision `real`, so 3D `/power` was good to ~1e-7 only | W3c / #177 | **fixed** on `dev` in PR #186 (#180); default-suite 3D power goldens regenerated, `shcse_big` / `clara_full` pending under #170 |
| Omitted longitudinal paraxial field $E_z$ breaks co-tilt invariance for planar/elliptical 3D even harmonics | W3d / #155 | open design decision as #178 |

---

## Invariants

Anything below must preserve these, and they are cheap to check:

1. **Default path bit-exact.** Verified by running a deck against a pristine `dev` build and
   comparing `/aperp` and `/power` byte for byte, plus all four `ctest` suites.
2. **Energy conservation by construction.** The coupling is one per-particle `ptilde` array
   shared between `getSource_*` and `dgamdz_f`; `test/testAveraging.pf` checks the balance
   through the real `getrhs` to 1e-13. Any new band or component must be added the same way.
3. **z2 stays the macroparticle coordinate**, with the ponderomotive phase computed on the
   fly, so the parallel decomposition, buffers, HDF5 chain and diagnostics keep working.
4. **Opt-in, and loudly rejected where invalid** rather than silently wrong.

---

## W1 — Land the 1D mode

**Done — merged into `dev` in UKFELs/Puffin#131 (`33c8eec`).** The decision recorded
here — merge without holding for the ~1% planar residual — was taken on the grounds that
later work should build on a merged base. The residual stays documented and tracked (#130).

Everything else it needed is in place: opt-in, default bit-exact, unit and e2e suites passing,
manual and benchmark documentation written. W2 (#134), W3 (#139, #146, #148, #166, #179),
W4 (#149), and W5 (#176) have all since landed on `dev`.

## W2 — 3D

Done. `chkAveraged` no longer rejects 3D, and the two pieces of physics 3D needs are in
`averaging.f90` alongside the rest of the model.

- **Averaged natural focusing** — `getAvgFocusCoef` / `getAvgFocusing`. It survives averaging
  only through products of two fast quantities: the `bz` beat against the quiver, plus, for a
  curved-pole undulator, the off-axis structure of `bx`/`by` sampled along the quiver
  excursion (focusing in x, defocusing in y — what canting the poles is for). The result
  reproduces the `sKBetaX_G` / `sKBetaY_G` the unaveraged solver derives from the same
  undulator field, in all three geometries, which `test/testAveraging.pf` asserts. The
  strong-focusing channel (`qFocussing`) is already slow and carries through unchanged, with
  one factor of alpha as in `dppdz_r_f`.
- **Diffraction carrier offset** — `getAvgCarrierKz2`, threaded into `multiplyexp` and
  `AbsorptionStep`. The physical wavenumber is `kz2_envelope - 1/2rho`; offsetting rather
  than freezing it at the carrier keeps diffraction frequency-dependent across the band, and
  the envelope's own `kz2 = 0` mode diffracts exactly as the carrier did on a resolved mesh.
- **Filter semantics** — the `sFiltFrac` cutoff is applied to the physical wavenumber, which
  makes it inert in averaged mode: every representable mode sits within ~`1/(2 lambdarPerCell)`
  of the carrier, far above any sensible cutoff. That is the right answer rather than a
  special case — a cut at envelope `kz2 = 0` would delete the carrier. Documented in
  `doc/manual.tex`.
- **Tests** — `testAveraging.pf` gained the `kbeta` checks above, the focusing signs, the
  carrier offset, and the `getrhs` energy balance through the 3D path (`getInterps_3D`,
  `getFFelecs_3D`, `getSource_3D`) for all three undulator types, and the W4 guards. 28 unit
  tests; all four ctest suites still pass and the default path is untouched.
- **Harness** — `benchmark/averaged/run_compare3d.py` and `compare3d.py`, on `deck3d.in` /
  `beam_file3d.in` / `seed_file3d.in`, so every number below is reproducible. It compares
  mesh-independent observables rather than differencing fields node by node as the 1D
  `compare.py` does, because the two runs' z2 meshes differ by an order of magnitude.

### Validated against the unaveraged solver

First, the two new pieces of physics in isolation. These were measured by hand on a variant
of `deck3d.in` — the same mesh and beam, but with the coupling or the diffraction switched
off to leave one effect at a time, which `run_compare3d.py` does not do for you. Averaged at
`lambdarPerCell = 1` and `stepsPerPeriod = 2` against `nodesPerLambdar = 12` and 30 steps:

| what | measure | agreement |
| --- | --- | --- |
| Natural focusing, helical | beam `sigmaXbar`, `sigmaYbar` over 20 periods | 2e-5 |
| Natural + strong focusing, plane-pole | beam `sigmaXbar`, `sigmaYbar` over 20 periods | 4e-7 |
| Diffraction | field transverse RMS growth, 20 periods, seed only | 1.2% |

The diffraction test is sensitive: with the carrier offset removed as a control, the field
is annihilated (`sum|A|^2` from 1.4e2 to 5e-20) because the high-pass filter then sees every
envelope mode as sub-cutoff.

Then the full comparison, `run_compare3d.py helical --plain 12:30 24:60 48:120`: a seeded
helical deck run 120 periods to power x29, averaged at `lambdarPerCell = 1` and 2 steps per
period against the unaveraged solver at three meshes, on 4 ranks.

| unaveraged | runtime | P ratio | bunching ratio | field sigma_x | beam sigma_x |
| --- | --- | --- | --- | --- | --- |
| n = 12, 30 steps | 245 s | 1.0698 | 0.9743 | 1.0055 | 1.0007 |
| n = 24, 60 steps | 613 s | 0.9976 | 0.9904 | 1.0030 | 1.0007 |
| n = 48, 120 steps | 1795 s | 0.9830 | 0.9947 | 1.0022 | 1.0007 |
| averaged | **14.2 s** | | | | |

**The gap at the unaveraged solver's own default mesh is the unaveraged solver's.** Bunching
converges monotonically towards 1 as its mesh refines - 0.974, 0.990, 0.995 - exactly the
signature the 1D study found, where linear deposition and linear interpolation each attenuate
a carrier sampled at 11 cells per wavelength. The transverse observables barely move at all:
the beam envelope holds 1.0007 at every mesh, and the field's transverse profile agrees to an
L2 of 7e-3 in x and 1.3e-2 in y.

Read the ratio partway up the run as well as at the end. Against n48, power holds 0.999
through the whole exponential phase and only drifts to 0.983 past zbar ~ 4.5, as the run
begins to roll over towards saturation - averaged and unaveraged are expected to part company
there, and the deck is deliberately run far enough to show it.

### Known interaction: node-count boundaries on a coarse mesh

`NBZ2_G = 37` (`setup_calcs.f90`) sizes the z2 absorbing boundary in **nodes**, not length.
That is 1.7% of an unaveraged z2 mesh and ~18% of a `lambdarPerCell = 1` envelope mesh of the
same physical length, so with `sBeta > 0` the averaged run absorbs far more of the field —
about 6% over 20 periods on the deck above, against 0.45% unaveraged. Same class of problem
as the `calcBuff` rounding in W7 (a node count that does not survive mesh coarsening), so it
is parked with W7 rather than fixed here. Until then, 3D averaged runs should set
`sBeta = 0`, or accept a wider absorber. `NBX_G` / `NBY_G` are unaffected: the transverse
mesh does not coarsen.

## W3 — Multiple field arrays

Split in two, because the storage and the physics are independent and the
storage unblocks viz work while the coupling derivation is outstanding.

### W3a — the polarisation grids. Done.

Averaged mode carries one envelope per linear polarisation: `nComp = 2`,
component 1 = x, component 2 = y. Unaveraged stays at 1, where a complex pair
already means `(A_x, -A_y)`. The `aperp` dataset's 4th dimension is
`2*nComp`, and `/runInfo` carries `nFieldComp` and `fieldCompMeaning`. Until
W3b, component 2 was slaved to component 1 (`setAvgSlavedComp`, now removed).

### W3b — the general coupling. Done — merged in #146.

Both components are driven, each with its own coupling, so any undulator
polarisation and any seed polarisation runs. The guard in `chkAveraged` and
`UndSection` is gone. The derivation is in the `averaging.f90` design note and
the manual; the short form:

- **Normalisation.** The stored envelopes are rms Cartesian ones,
  `A_c = sqrt(2) Re[B_c exp(-i psi)]`, so `|B_c|^2` is the period average of
  `A_c^2`. This is the roadmap's earlier `Atilde_c` divided by `sqrt(2)`, and it
  is what removes the "factor of a half" this section used to predict: with it,
  the source, the energy equation and `gPowerP` keep exactly their single-
  envelope form, so nothing in `getSource_*`, `dgamdz_f` or the power path
  changed. Planar has `B_x = Atilde`, `B_y = 0`; helical `B_x = Atilde/sqrt(2)`,
  `B_y = i B_x`.
- **Coupling.** The electrons see the field only through `p_x A_x + p_y A_y`,
  which does not mix the components. Averaging over a period with the signed
  figure-of-eight `xi`:

      q_x = -(alpha cy / sqrt(2)) [J0(xi) - J1(xi)] exp(-i theta)
      q_y = -i (alpha cx / sqrt(2)) [J0(xi) + J1(xi)] exp(-i theta)

  `q_c` replaces `pperp` for component `c` in both the source and the energy
  equation. In the helicity basis `(q_x -+ i q_y)/sqrt(2) = -alpha (u-+ J0 - u+- J1)`:
  today's `alpha (u- J0 - u+ J1)` on the resonant helicity, and `J0`, `J1` swapping
  partners on the other, which is why one envelope could only carry helical
  and linear undulators.
- **Code.** `getResonantMomentum` fills one column per component; `getrhs`
  interpolates once, then gathers, deposits and sums `dGamma/dz` per component;
  `nEnv = nComp`. The seed is laid into both Cartesian envelopes, so the old
  "seed polarisation not representable" warning is gone too.
- **Focusing.** Unchanged and still correct here: the quiver terms are general,
  and the curvature term is nonzero only for the curved pole, which has no
  polarisation parameter. The caveat below still applies if that ever changes.

**Validated.**

- *Regression.* Planar is bit-identical to `dev` in 1D and 3D (`/power` and
  `B_x`, `B_y` exactly zero). Helical `/power` matches to 3e-15 (1D) and
  bit-identically (3D), with `B_x` = old envelope `/ sqrt(2)` to 1e-14 and
  `B_y = i B_x` exactly. All four ctest suites pass.
- *Unit tests.* The brute-force averaging test now checks `q_x` and `q_y`
  separately, through `getResonantMomentum` itself, for planar, helical,
  linear-along-y, two elliptical cases and the opposite helicity, at two
  energies each. Energy balance through `getrhs` holds to 1e-13 with unrelated
  fields in the two components, for elliptical and linear-along-y in 1D and 3D.
  A deliberate error in the y Bessel factor fails three tests independently.
- *End to end.* Averaged mode had no e2e coverage at all, and every unaveraged
  golden was plane-pole or the `'puffin'` (1, 1) type without ends. Five small
  1D suites now pin averaged planar, helical and elliptical, and unaveraged
  `'helical'` and elliptical, all with undulator ends, both field components
  compared to 1e-10 (`test/testMPIIntegrationPolarisation.pf.in`). The same
  Bessel-factor error fails the averaged elliptical one, and the #147 ramp
  change fails both unaveraged ones.
- *Against the unaveraged solver*, 1D seeded deck, averaged at
  `lambdarPerCell = 1`, `stepsPerPeriod = 2`; power ratio and envelope L2 over
  both components at the last write, y fraction of the mid-bunch power:

  | undulator (ux, uy) | seed | P ratio n12 / n24 / n48 | env L2 at n48 | y fraction unavg / avg |
  |---|---|---|---|---|
  | planepole (0, 1) | x | 1.0721 / 0.9858 / 0.9668 | 1.29e-2 | 0 / 0 |
  | helical (1, 1) | resonant | 1.0863 / 1.0126 / 0.9973 | 5.6e-3 | 0.4974 / 0.5000 |
  | elliptical (0.5, 1) | circular | 1.0854 / 1.0046 / 0.9875 | 8.4e-3 | 0.2346 / 0.2361 |
  | elliptical (1, 0.6) | circular | 1.0943 / 1.0137 / 0.9968 | 4.4e-3 | 0.6999 / 0.7020 |
  | linear along y (1, 0) | y | 1.0938 / 1.0050 / 0.9858 | 7.6e-3 | 1 / 1 |
  | linear along y (1, 0) | circular | 1.0849 / 1.0045 / 0.9871 | 7.3e-3 | 0.9116 / 0.9122 |
  | opposite helicity (-1, 1) | its resonant helicity | 1.0863 / 1.0126 / 0.9973 | 5.6e-3 | 0.4974 / 0.5000 |

  Planar and helical at n12 reproduce `dev`'s 1.0721 and 1.0863 exactly. Every
  case converges towards 1 as the unaveraged mesh refines, and the elliptical
  cases sit between planar (whose `/power` includes harmonics the averaged mode
  cannot carry) and helical (which has none), as their harmonic content says
  they should. The polarisation of the output tracks to 0.2-0.3%.

  The opposite helicity, seeded with its own resonant helicity, reproduces
  helical to every printed digit in both solvers, as the x -> -x mirror says it
  must.

  In 3D (`deck3d.in`, diffraction and a matched beam, 4 ranks), power ratio
  at n12 / n24 / n48 and bunching at n48 - full tables, and the per-write
  series, in `benchmark/averaged/README.md`:

  | undulator (ux, uy) | P ratio | bunching |
  |---|---|---|
  | elliptical (0.5, 1) | 1.1080 / 1.0052 / 0.9836 | 0.9933 |
  | elliptical (1, 0.6) | 1.0820 / 0.9880 / 0.9686 | 0.9969 |
  | planar (0, 1) | 1.1152 / 0.9983 / 0.9709 | 0.9932 |
  | linear along y (1, 0) | 1.0643 / 0.9541 / 0.9290 | 0.9831 |

  Elliptical and planar follow the helical 3D study's pattern, with field and
  beam sizes within 0.8%. Linear along y is 4% further off, and the next
  bullet but one says why that looks like the unaveraged solver.

**Found on the way, not ours.**

- *Linear-along-y is not the mirror of planar in the unaveraged solver.*
  Averaged mode gives identical power for `planepole` and `(ux, uy) = (1, 0)`
  with a y seed, as it must; the unaveraged solver gives (1, 0) 2.0% less, at
  n12 and at n48 alike, while `'puffin'` at (0, 1) reproduces `planepole`
  exactly. So it is x against y, not the type. In 3D the gap is 4%, and the
  mean momenta locate it: for the x wiggle both solvers' slow `<p_x>`, `<p_y>`
  agree to ~1e-5, but for the y wiggle the unaveraged `<p_y>` drifts steadily
  (-3.72e-3 to -2.86e-3) where the averaged one stays put, as a pure `bx`
  undulator with no y dependence says it should. Not traced to a cause; one
  candidate is that the x-driving field is `by ~ sin` and the y-driving one
  `bx ~ cos`, so the two undulators start a quarter period apart in phase and
  the unaveraged entry differs.
- *A negative `sA0_X` or `sA0_Y` crashes Puffin* with `MPI_ERR_TRUNCATE` in
  `MPI_Alltoallv` on one rank, in both modes and on `dev`'s binary. A seed of
  the opposite helicity needs one; two seeds with `ph_sh` differing by `pi` work
  around it.
- *`compare3d.py` could not read any averaged dump written since W3a*: it
  assumed one complex pair per node. Fixed here.

**Still open from the original W3b notes:** non-harmonic bands for two-colour
and multi-energy beams. Not started. Harmonic bands are W3c, below.

- **Focusing**, kept for when the curved pole gains a polarisation parameter:
  `getAvgFocusCoef`'s curvature term is pinned to the curved-pole type, where
  `cx = 0, cy = 1`. It previously read `cy^2` in `cNatX` and `cy` in `cNatY`;
  both were dropped because nothing could distinguish `cy^2`, `cy` and `1`
  there: the curved branches of `getBXfield`/`getBYfield`/`getBZfield` carry no
  `fx` or `fy` at all, and `calcScaling` leaves `kx_undulator` untouched for
  every other type. If either changes, the term must be worked through from the
  period average of the real `dppdz_r_f`/`dppdz_i_f`. A curved pole is not
  `x <-> y` symmetric, so it should not be expected to come out as a transposed
  pair.

### W3c — harmonic bands. Done — merged in #148 (odd) and #179 (3D even).

`avgHarmonics = 3, 5` in `&MDATA` carries those odd harmonics as extra bands,
one Cartesian pair each on the same component axis: `nComp = 2 * nBands`,
fundamental first, then ascending, recorded per component in `/runInfo`
`fieldCompHarmonic`. Default is the fundamental alone.

- **Coupling.** Band h holds `A_c = sqrt(2) Re[B_c^(h) exp(-i h z2/2rho)]` and
  couples through

      q_x^(h) = -(alpha cy / sqrt(2)) (-1)^m [J_m(h xi) - J_(m+1)(h xi)] exp(-i h theta)
      q_y^(h) = -i (alpha cx / sqrt(2)) (-1)^m [J_m(h xi) + J_(m+1)(h xi)] exp(-i h theta)

  `m = (h-1)/2`, derived again in the `averaging.f90` design note and the manual
  (Jacobi-Anger on the figure-of-eight; the slow term needs `n = -(h +- 1)/2`).
  At h = 1 these are the fundamental's couplings, which keep their own code
  path (`avgJJ`, `bessel_j0/j1`) so nothing about a run without bands changes.
  The original notes' `JJ_h` was right up to the `(-1)^m`.
- **Code.** `getResonantMomentum` fills two more columns per band;
  `getrhs` already looped over `nEnv`, so the source and `dGamma/dz` pick the
  bands up with no change to their structure, and invariant 2 holds summed over
  every component. `diffractIM` passes each component's harmonic to
  `DiffractionStep`, so the carrier offset, the absorber and the filter use
  `-h/2rho`. `gPowerP` already summed `nEnv`. Seeds are fundamental-only; the
  bands start at zero.
- **Guards.** `chkAveraged` rejects even harmonics, values below 3, duplicates,
  and `avgHarmonics` without `qAveraged`, and repeats its energy-spread and
  `mag` band warnings at `h` times the detuning for the highest band.
  `calcSamples` warns when the beam has `iMPsZ2PerWave <= 2h`.
- **Not carried.** Even harmonics and the off-axis harmonic coupling (both zero
  on axis), any helical harmonic (`xi = 0`), harmonic seeds.

**Validated.**

- *Regression.* The default path is byte-identical to `upstream/dev`: every
  dataset of every dump, 1D averaged planar and elliptical, 1D unaveraged, 3D
  averaged helical with diffraction, and all nine pre-existing ctest suites.
- *Unit tests.* Brute force for q^(3), q^(5) through `getResonantMomentum` for
  planar, linear-along-y, two elliptical cases, helical and the opposite
  helicity (the last two must vanish); the planar factors against the textbook
  `J_m(h xi) - J_(m+1)(h xi)`; columns 1-2 bit-identical with bands on; energy
  balance through `getrhs` to 1e-13 with six components carrying unrelated
  fields, 1D and 3D, taper and ramps; every `avgHarmonics` rejection. Dropping
  the `(-1)^m`, or flipping the sign of `J_(m+1)` in the x factor, fails four
  tests each.
- *End to end.* `avg_planar_harm_ends`, six components compared to 1e-10; a
  0.1% error in `J_(m+1)` fails it.
- *Against the unaveraged solver*, 1D seeded planar deck, 16 macroparticles per
  wavelength (full tables in `benchmark/averaged/README.md`, "Harmonic bands"):
  at the last write the 3rd harmonic converges onto the averaged result as the
  unaveraged mesh refines, 1.143 / 1.027 / 1.000 / 0.994 at n24 / 48 / 96 /
  192. The 5th does not: 1.03 / 0.91 / 0.85 / 0.83, against an unaveraged
  reference that has settled to ~1.5%. The averaged side is converged in step,
  cell size and beam sampling. The dropped A-term accounts for about 3 points
  of the 5th's gap. Late in the run the harmonics come from nonlinear harmonic
  generation, so they inherit the fundamental's 1.7% deficit with levers of
  ~2.4 (h = 3) and ~5 (h = 5). Taking that out leaves ~9% low on the 5th and
  ~4% high on the 3rd, cause not identified. Elliptical (0.5, 1) at n48 is
  further off on both (1.054, 0.827, against planar's 1.027, 0.914). These ratios were rerun after #149's per-particle xi; the
  supporting runs (convergence, A-term, sampling, elliptical) predate it.
- *Back-action, the W6 question.* The bands change the averaged fundamental by
  -6e-6 at the end of the deck, and total `/power` moves 0.09% towards the
  unaveraged solver. The planar fundamental gap is not harmonic.

**Found on the way.** The harmonic content recorded in W3b's earlier
decomposition (~2% at aw ~ 1, and the "3rd + 5th harmonic" column in the
benchmark README) was a beam-sampling artefact: at `deck.in`'s 4 macroparticles
per wavelength the 3rd and 5th harmonics alias onto the fundamental's
bunching. At 16 per wavelength the 3rd is 0.09% of the fundamental and the 5th
0.0002%. Both solvers alias identically, so the averaged bands reproduce the
aliased values too (3% and 12%).

**Open.**

- The 5th-harmonic gap. Next candidates: terms second order in the
  figure-of-eight (h^2 larger at the 5th), and the fundamental field's coupling
  to the 5th through the even-harmonic bunching that goes with the A-term.
- Per-band integrated power datasets (`power_h*`, `powerSI_h*`) and viz support
  are now **done** (PR #176, #152); `compare_sase.py` / `compare3d.py` still
  read only the fundamental's two components.
- **Bands overlap below `lambdarPerCell = 0.5`.** Each band's mesh then holds
  more than +/-1 carrier frequency about its harmonic, and radiates everything
  there with its own coupling: on #149's case B (0.125, a module at 0.75 of
  the carrier) the bands add 3.7% (1D) and 5% (3D) of spurious power at the
  0.75 colour and its images. `chkAveraged` now warns when the band
  half-width exceeds half the smallest spacing between carried bands
  (`getAvgBandGap`); it does not refuse, and the bands still overlap if the
  user runs anyway. Benchmark README, "The bands on #149's lattice cases".
- `chkAvgLattice` now scales a module's resonance shift by the highest band,
  as the energy-spread warning does, so a taper or detuning that keeps the
  fundamental in band but takes band h out is warned about. When h times the
  shift exceeds 1 carrier frequency no `lambdarPerCell` can hold that band
  without the bands overlapping, and the warning says so.
- **3D diffraction & even harmonics (resolved after #148).** 3D harmonic-band
  diffraction is now pinned by three 3D e2e suites (`avg_harm_3d_planar`,
  `avg_harm_3d_elliptical`, `avg_harm_3d_local`, PR #177). The spurious 2nd/5th/6th
  harmonics seen before saturation in #148's unaveraged 3D reference were traced
  in #155 step B1 to `1/N_p` transverse macroparticle discreteness noise at
  `nseqparts = 61` (raising to `3841` restores physical ordering and monotonic
  transverse-mesh convergence). First-order 3D even-harmonic bands (`avgEvenCoupling`
  + slope gather/scatter `getInteract_3D_slope`) merged in PR #179 and were
  documented in PR #181; step B5 concluded that staying at first order is
  sufficient (higher even harmonics are already nonzero at first order for planar/elliptical
  and physically negligible for helical). Whether to add paraxial $E_z$ to restore
  planar/elliptical co-tilt invariance is tracked in #178.
- **Real-valued carrier frequencies and per-band `z2` sampling** are tracked in
  #155 (step A2 — `tAvgBand {freq, harm}` descriptor — merged in PR #166; Parts A3
  and C remain open). Strongly non-harmonic bands are a separate design question (#164).
- #149's lattice figures ran at 4 macroparticles per wavelength (1D), which
  aliases the harmonics in both solvers. At 16, 1D A's gap is 2.6% not 4.4%,
  and 1D C's end bunching 0.941 not 0.880; the manual's taper bunching figures
  (5% and 17% low) were measured at 4 and may move too.

### Original notes

Elliptical undulators and harmonic bands are the same structural problem: more than one
envelope. Doing them as one generalisation is much cheaper than twice.

- **General elliptical.** A single envelope is exact only for helical (`u+ = 0`) or linear
  (`|u+| = |u-|`); elliptical needs the two helicity components as independent envelopes,
  since their coupling ratios differ. Done in W3b above, with Cartesian rather
  than helicity envelopes, which keep the two couplings separate.
- **Harmonic bands (#129).** An extra envelope per odd harmonic, carrier `exp(-i h z2/2rho)`,
  coupling `JJ_h = J_((h-1)/2)(h xi) - J_((h+1)/2)(h xi)`, reducing to today's `J0 - J1` at
  `h = 1`. Recovers both the missing harmonic output (~2% of radiated power at aw ~ 1 - an
  aliasing artefact, it turned out; ~0.09% at a beam that resolves the 5th, see W3c) and
  the harmonics' drive on `dGamma/dz`.
- **Sequencing:** both wanted the field storage to be an object rather than loose module
  arrays, which was #107. **That is now done**, so the storage a second envelope needs
  already exists in both places it has to:
  - `ctx%field` (`tFieldValues`) holds the mesh-resident arrays and the decomposition.
  - `work%env(:)` (`tRK4Workspace`) holds the integrator's stage arrays and the inner-mesh
    field, already indexed by envelope. `nEnv` is set in one place, `allact_rk4_arrs`.
- **Where the envelope loop goes:** inside `getrhs`, not around it. Two reasons, and both
  are load-bearing. Locating each macroparticle's nodes and computing its interpolation
  weights is identical for every envelope, so one pass scattering to N envelopes is strictly
  cheaper than N passes. And invariant 2 needs every envelope's contribution summed into
  `dGamma/dz` through the same per-particle `ptilde`, which `testAveraging.pf` checks to
  1e-13 — looping outside `getrhs` would break that balance.
- **The signature work this implies:** `derivs` and `getrhs` still take the stage arrays
  positionally, 18 arguments each, which is why they cannot currently loop. Collapsing them
  to `(sz, istage, work, ctx)` is the enabling change and belongs with this workstream
  rather than with #107, which had no second envelope to justify it.
- **Acceptance:** energy balance summed over components; elliptical reproduces helical and
  planar as limiting cases; harmonic power compares like-for-like against an unaveraged run.

## W4 — Compatibility

Done. Guards are in and unit tested, and the three compatibility questions the roadmap
raised — periodic meshes, lattices, restart and HDF5 input — are each answered below. One
finding is left open, and it is not ours: a `dev` bug in the parallel field decomposition
that averaged mode happens to reach sooner than the unaveraged solver does.

### Done

- **Restart and HDF5 input — rejected, per "rejection first".** `chkAveraged` now refuses
  `qResume`, `iReadH5Field` (field_file), and HDF5/MASP macroparticle input, each with a
  message saying why. These are the silently-wrong cases: a resolved field read into an
  envelope array, or a `pperp` that still carries the quiver, both look plausible. Converting
  instead of rejecting needs dump metadata saying which mode wrote the file, which is the
  W5 item.
- **Far-from-resonance decks.** The envelope mesh holds roughly `1 +/- 1/(2 lambdarPerCell)`
  of the resonant frequency. A seed `freqf` outside that band is now a hard error; a beam
  energy oscillation (`mag`) or energy spread wider than the band warns. `testAveraging.pf`
  pins every branch, including that none of it fires with the mode off.
- **Periodic mesh** (`meshType = 1`) **works.** On a 6-wavelength periodic 1D mesh, averaged
  against unaveraged: total power to 0.28%, mean energy to 5e-7. It works wherever the mesh
  still decomposes across the ranks in use — see the `qUnique` finding below for where it
  does not, which turns out not to be an averaged-mode problem.
- **Lattices: modules and drifts are equivalent, as the roadmap assumed.** `sZ` reaching
  `getrhs` is global zbar (`und%z_taper_start + szl`), so the averaged ponderomotive phase
  and the unaveraged quiver phase are the same quantity across a module boundary. Measured on
  three helical modules against the same total length as one:

  | lattice | power ratio avg/unavg | bunching ratio |
  | --- | --- | --- |
  | single module, 60 periods | 1.0811 | 1.0139 |
  | 3 modules back to back | 1.0812 | 1.0139 |
  | 3 modules + 2 drifts | 1.0754 | 1.0113 |

  (Re-measured with the resonant-helicity seed; the first numbers recorded here were a few
  per cent off for the reason given under chicanes below.)

### Chicanes work, at any slip

An earlier version of this section reported that a half-integer chicane slip made the power
ratio collapse to 0.54, and explained it as near-cancellation amplifying the model
difference. **That was an artefact of the test, not a property of the mode.** The test deck's
seed (`benchmark/averaged/seed_file.in`) is linearly polarised, and the lattice used a
*helical* undulator. One envelope pins the ratio of the field's two helicity components at
`u+/u-`, which is zero for helical, so the opposite helicity cannot be represented at all and
half a linear seed's power is dropped - correctly, it does not couple to the beam, but
silently. The harness for the 1D study sets `sA0_Y` to match the undulator for exactly this
reason; the ad-hoc lattice runs did not.

The giveaway was in the data and went unnoticed: the power ratio was already exactly 0.5000
at zbar = 0, before either run had done anything. With the resonant-helicity seed:

| `chic_slip` (λr) | P unaveraged | P avg | P ratio | bunching ratio | ratio at zbar = 0 |
| --- | --- | --- | --- | --- | --- |
| 0.0 | 1.168e+0 | 1.256e+0 | 1.0754 | 1.0113 | 1.0000 |
| 0.5 | 6.075e-2 | 6.016e-2 | **0.9905** | 1.0163 | 1.0000 |
| 1.0 | 1.167e+0 | 1.255e+0 | 1.0754 | 1.0113 | 1.0000 |

The half-wavelength slip agrees to **1%** - better than the in-phase cases do. It looked
catastrophic before because that configuration de-phases the beam on purpose and keeps the
field near its seeded level, so the dropped half of the seed dominated the total; in the
in-phase cases the field grew ~30x and swamped it, which is why those rows looked fine.
Dispersion is likewise clean.

**So there is no chicane limitation, and the claim that near-cancellation regimes amplify the
model difference is withdrawn - it was never supported by anything but this artefact.** The
arithmetic never worked either: a 2% coupling difference propagating through a 3.8x amplitude
suppression gives of order 10%, not a factor of two.

Two guards now exist so this cannot recur silently:

- `getSeed` warns when the seed's polarisation is not one a single envelope can hold, naming
  the fraction of the seed power it actually reproduces. A linear seed on a helical undulator
  reports 50%; a linear seed on a planar one is exact and stays quiet, because there
  `u+ = u-` and the envelope carries both helicities.
- `compare3d.py` reports the power ratio at the first write and warns if it is not 1, since
  any deviation there means the two runs did not start from the same field and nothing
  downstream is a comparison of the physics. `run_compare3d.py` sets the seed polarisation
  from the undulator type, as the 1D harness does.

### Drifts do not slip a whole number of radiation wavelengths

Worth recording because it is easy to assume otherwise, and because it is what makes the
"modulo λr" framing above the right one. A `DR` element is specified in **undulator**
periods. Inside the undulator, resonance makes one undulator period exactly one radiation
wavelength of slippage - that is how Puffin's scaling is built, `p2 = 1` at resonance and
both `zbar` and `z2` advance by 4πρ. In a drift there is no quiver, so `1 - beta_z` falls
from `(1 + aw^2)/2gamma^2` to `1/2gamma^2` and the same `zbar` buys a factor `1/(1 + aw^2)`
as much `z2`.

Measured by differencing two lattices that differ only by the drift, with field coupling off
so the advance is purely kinematic:

| | slippage from `DR 4.0` |
| --- | --- |
| unaveraged | 1.976581 λr |
| averaged | 1.976581 λr |
| predicted, 4/(1 + aw^2) at aw = 1.0122 | 1.9758 λr |

0.04% from the analytic value, and the two solver modes agree to seven significant figures -
so the drift slippage itself is handled identically, which is the part that had to be checked.
At `aw ~ 1` a drift slips about half a wavelength per undulator period, so a lattice that
wants the beam back in phase after a drift has to put the remainder in deliberately. The
CLARA lattice in `test/inputs/1D/osc_taper.latt` does exactly that, with a dispersionless
`CH` used as a phase shifter after each drift.

### Detuned modules and tapers (2026-10-26)

The lattice comparisons above used identical modules. Modules detuned through alpha, and
tapers, are now compared too: `benchmark/averaged/run_compare_latt.py`, numbers in the
README's "Lattices: detuned modules and tapers". In short:

- **A detuned module acting on carrier radiation is fine.** Two modules, the second detuned
  by 0.5% to 40% in resonant frequency, seeded at the carrier only: power at the end within
  the undetuned case's own residual (helical 0.993-1.002 against 0.978 undetuned), bunching
  to ~1% where it is not small.
- **Radiation at a module's own resonance costs what the band says, for helical.** Seeded
  at f, `lambdarPerCell` 1 amplifies a quarter as much as it should at f = 0.6 or 1.4, and
  0.125-0.25 wavelengths per cell brings every case within a few per cent. The loss is
  linear deposition and interpolation, sinc^2 each, and with the module's gain it is
  large well inside the nominal band.
- **Planar and elliptical had a second error on the red side, now fixed.** f = 0.75
  stalled at 0.76 and f = 0.6 at 0.49 at any cell size, because the figure-of-eight `xi`
  was evaluated against the carrier and radiation at f needs `f xi`. `avgJJ` now takes
  `xi_j / p2_j`, the frequency each particle is resonant with. Planar then converges as
  helical does (0.967 and 0.950 at 0.125 wavelengths per cell). On resonance it is
  O(rho): resonant planar power moves 0.9624 to 0.9639 of unaveraged, and SASE gain length
  and saturation power by 0.03% and 0.1%. The averaged planar and elliptical goldens were
  regenerated.
- **Tapers keep power and mean energy, and lose the detrapped electrons' bunching.** Gentle
  through very strong post-saturation tapers: power to 1-2% throughout, mean energy to
  2e-4. Bunching is 5% low when three quarters of the beam advances 0.6 rad per period off
  resonance, and 17% low when all of it advances 1.46 rad.
- **Setup warning.** `chkAvgLattice` (`checks.f90`) warns for any undulator module whose
  resonance, over the alpha range of its taper, lies outside 1 +/- 1/(2 `lambdarPerCell`).
  It runs at the end of `init`, because `chkAveraged` runs before the lattice file is read.
  It only prints. Given the band-edge numbers above, inside the band is necessary, not
  sufficient.

### Open, and pre-existing on `dev`: periodic meshes on the duplicated-mesh path (#132)

When the active field region is too small to give every rank a slab, `getFStEnd` sets
`qUnique = .false.` and the region is duplicated on every rank with the particles still
distributed. **That path is correct on a temporal mesh and broken on a periodic one.** It
takes both conditions, and neither alone.

**Condition 1 - fewer than two active-region nodes per rank.** `qUnique` is false exactly
when `n_act_g < 2 * nprocs`. Mapped by varying mesh size and rank count independently, on a
periodic mesh at `lambdarPerCell = 1`:

| nz2, down / ranks, across | 1 | 2 | 3 | 4 | 5 | 6 |
|---|---|---|---|---|---|---|
| 2 | ok | fail | fail | fail | fail | fail |
| 3 | ok | fail | fail | fail | fail | fail |
| 4 | ok | ok | fail | fail | fail | fail |
| 5 | ok | ok | fail | fail | fail | fail |
| 6 | ok | ok | ok | fail | fail | fail |
| 7 | ok | ok | ok | fail | fail | fail |
| 8 | ok | ok | ok | ok | fail | fail |
| 9 | ok | ok | ok | ok | fail | fail |
| 10 | ok | ok | ok | ok | ok | fail |
| 12 | ok | ok | ok | ok | ok | ok |

Exactly `nz2 >= 2 * nprocs`, boundary inclusive. One rank never fails. The unaveraged solver
reaches the same line, just at more ranks, because it never coarsens: on the same periodic
deck it needs 7 ranks at `nodesPerLambdar = 12` where averaged mode needs 4 at `nz2 = 7`.

**Condition 2 - a periodic mesh.** On a temporal mesh the duplicated path is not merely
non-fatal, it is exact. A 1 to 4 lambda_r beam on a 60 lambda_r mesh gives `n_act_g = 2`, so
`qUnique` is false from 2 ranks up, and `/power` at 2, 3, 4 and 6 ranks is **bit-identical**
to the single-rank run in every case.

**Why.** The one defect is `ez2_GGG = 1` in `getFStEnd`'s field-based branch, where
`ez2_act = NZ2_G`; the electron-based branch above it correctly writes `ez2_GGG = ez2_act`.
The non-unique branch then takes `ez2 = ez2_GGG`, and what happens next depends on the mesh,
because `calcBuff` treats the two differently:

- **Periodic:** the last rank does `bz2 = ez2 + bz2PB`, so the buffer is derived *from* the
  bad `ez2` and stays short. Measured on a 7-node mesh at 4 ranks: `fz2 = 1, ez2 = 5,
  bz2 = 5` with particles legitimately at node 6, flagged out of bounds. Every retry
  re-derives the same region, the three emergency rearrangements fail, and it stops - with
  exit status 0. The output is wrong too: the initial `/power` has 3 of 7 nodes nonzero and
  sums to 43% of the 2-rank value.
- **Temporal:** that block is skipped. `bz2` keeps its particle-derived value, and the
  `.not. qUnique` block then sets `ez2 = bz2`, repairing the bad value before anything reads
  it. Hence bit-exact.

So `ez2_GGG = 1` is a genuine defect with a narrow blast radius: periodic meshes, at fewer
than two nodes per rank. It is also not the whole story - setting `ez2_GGG = ez2_act` turns
the clean stop into a segfault inside `free()`, and that site was not isolated.

**What it costs.** A single-cycle periodic run is `nz2 = 2`, so it works on one rank and
fails on any more. That is the case this most obviously blocks. Until it is fixed, periodic
runs need `nz2 >= 2 * nprocs` - use fewer ranks, a smaller `lambdarPerCell`, or more
`sperwaves`. Temporal meshes are unaffected at any rank count.

Fixing it is work on the parallel decomposition rather than a one-liner, and it belongs to
`dev` rather than to this branch, since it changes shared code the unaveraged e2e goldens
depend on. Filed upstream as UKFELs/Puffin#132, with a reproduction on the committed
`inputs/simple/3D/CLARA/single-slice` deck: `nz2 = 21` there, so it runs at 10 ranks and
fails at 11.

## W5 — Diagnostics, metadata and viz

Done.

### Dump metadata

`writeRunAtts` (`io/hdf5PuffLow.f90`) writes four attributes into `/runInfo` of every dump —
field, electron and integrated — in **both** solver modes, so a reader never has to branch on
their presence:

| attribute | meaning |
| --- | --- |
| `qAveraged` | 0 or 1, the solver mode that wrote the file |
| `kz2Carrier` | carrier the stored field is an envelope about, so `A_perp = aperp * exp(i kz2Carrier z2)` holds in both modes; 0 unaveraged, where applying it is a no-op |
| `lambdarPerCell` | z2 cell size in resonant wavelengths, **measured from the mesh**, not copied from the input of the same name |
| `pperpMeaning` | whether electron `px`, `py` carry the undulator quiver or only their slow (betatron) part |

`lambdarPerCell` is measured rather than copied deliberately. The input is meaningless
unaveraged — writing it there would have claimed 1 where the mesh is really
`1/(nodesPerLambdar - 1)` — and even in averaged mode the mesh is rounded to a whole number
of nodes, so a deck asking for 2.0 can get 1.99776. The attribute is always true about the
file it is in.

This is also what would let W4's blanket `qResume` rejection become a conversion: the
rejection exists only because nothing in a dump said which mode wrote it. That is no longer
the case for dumps written from here on, though a conversion still has to be written, and
old dumps still carry no marker.

### Viz tools

`utilities/pyPlotting/puffin_viz_data.py` gains `is_averaged`, `carrier_kz2`,
`lambdar_per_cell`, `mode_label`, `band_edges`, `spectrum` and `reconstruct_resolved`, all
falling back sensibly on files written before the metadata existed. The viewers use them:

- **Spectra are about the carrier.** Unaveraged, the two field components each have their own
  real spectrum. Averaged, they are the halves of one complex envelope, so the transform is
  the complex one and its frequencies are offsets: `w/wr = 1 - 4 pi rho f_env`. The sign
  follows from `A = Atilde exp(-i z2/2rho)` — a positive envelope wavenumber is a *lower*
  physical frequency — and is checked against the physics independently rather than against
  the same formula.
- **The representable band is drawn.** Beyond `1 +/- 1/(2 lambdarPerCell)` an averaged
  spectrum is showing aliases, so the viewers mark the edges.
- **Titles say what is plotted** — "envelope, 2 λr/cell" against "resolved field", `|Ã⊥|`
  against `|A⊥|`. Power and intensity are numerically unchanged, because the envelope is
  normalised so `|Atilde|^2` is the period average of `|A_perp|^2`; only the symbol moves.
- **`reconstruct_resolved`** rebuilds `A_perp` from the envelope on an upsampled mesh, for
  showing someone what the field looks like. It is documented as a view rather than data:
  the envelope is interpolated linearly, so it is exact only insofar as the envelope is slow.

**Verified on real dumps.** `environment.yml` declared `python=3.11` but none of the packages
the plotting utilities actually import, and the `puffin` environment had drifted to having no
Python at all — so the viz code could not be run. `numpy`, `h5py` (pinned to the
`mpi_openmpi` build, so it resolves against the solver's own parallel HDF5) and `bokeh` are
now declared there and in `BUILD.md`. Installing them left `hdf5`, `openmpi`, `fftw` and
`gfortran` untouched and all four ctest suites still pass, which matters because the e2e
goldens are bit-exact.

With that, both viewers run to completion on averaged and unaveraged output, and the numbers
check out on real files:

| | z2 mesh | spectrum range in w/wr | peak |
| --- | --- | --- | --- |
| averaged, 1 λr/cell | 956 | 0.501 to 1.500 — exactly the band | 1.0000 |
| unaveraged, n = 12 | 10506 | 0.000 to 5.501 — Nyquist at 11 cells/λr | 1.0001 |

Both peak on resonance, which a resonantly-seeded deck requires; all of the averaged run's
spectral power falls inside the band; and `reconstruct_resolved` takes 956 envelope nodes to
15281, preserving peak `|A|` while going from 5 zero crossings to 1909 — the carrier
appearing, which is the point of it.

## W6 — Finish the accuracy map

- **rho scan (#130)** — deferred; characterises the ~1% planar remainder.
- **Harmonic back-action** — measured in W3c: -6e-6 on the fundamental, and the harmonic
  content itself 0.09%. Not the planar remainder. The 5th-harmonic gap W3c found is the
  new open item.
- **Planar coupling off the carrier.** Done: the Bessel factor is taken at each
  macroparticle's own resonance, `xi_j / p2_j` (see W4, detuned modules). The harmonic
  bands take `h xi_j` with the same `1/p2_j`.
- **Model the dropped A-term.** The radiation-driven transverse momentum accounts for ~0.55%
  in both polarisations. Its slow effect on p2 can be added analytically, removing a known
  error rather than documenting it.
- **A deck that can discriminate cell size.** Done in 1D — `benchmark/averaged/sase.in`,
  `run_compare_sase.py`, `compare_sase.py`. See below.

### SASE, 1D. Done

The one case every earlier validation was missing: shot noise instead of a seed, run 340
periods to zbar 21.4 (~24 gain lengths) through seven orders of magnitude of growth and
past saturation. Planar, rho = 0.005, the `deck.in` beam with the z2 sampling raised to 8
macroparticles per wavelength and the bunch ends rounded over three resonant wavelengths.
Numbers and tables in `benchmark/averaged/README.md`.

**The averaged mode reproduces SASE.** Against the unaveraged solver at `nodesPerLambdar =
48`, 120 steps: gain length 0.16% (~0.3% against the Richardson limit), saturation power
1.2% low, saturation position identical, in-band field energy 0.5% low at saturation and
within 2% through the exponential regime, spectral centre 1e-5 in `w/wr`, spectral width
0.5% narrow, bunching within 1.6%. 17 s against 756 s — 44x, and 12x against the
unaveraged solver's own default mesh.

**The mesh-refinement series is what makes that a statement about the model.** At the
unaveraged solver's default mesh the averaged gain length is 1.8% short, which compounds
over thirteen gain lengths into an in-band energy ratio of 1.39. Refining the mesh
collapses it: 0.9816, 0.9980, 1.0016 in gain-length ratio over n = 12, 24, 48, with the
spectral centre and width and the bunching converging onto the averaged values in step. A
single-mesh comparison would have charged the unaveraged solver's own discretisation error
to the averaged model, in every observable at once — exactly the trap W2 and the 1D study
already found for power, now confirmed to apply to the growth rate.

**The two runs stay the same shot.** The surprise. With identical shot noise the
normalised overlap of the averaged envelope with the demodulated unaveraged field is
0.9958 at zbar 1.3 and 0.9999 or 1.0000 at every write from zbar 3.8 to saturation. SASE
is chaotic and the expectation was that any difference in the coupling would be amplified
through the gain until the two were different shots with the same statistics. They are
not: the averaged solver reproduces the unaveraged one spike by spike, so the comparison
is pointwise after all and the five-shot ensemble (below) only confirmed it.

**The ensemble puts the bias in context.** Five realisations: the shot-to-shot spread in
gain length is 1.4%, seven times the 0.2% mean difference between the modes, and the two
modes' spreads agree to 1%. The difference is systematic and the same sign every shot,
which is what a paired comparison should give — a small reproducible bias, not scatter.

**Coherent spontaneous emission is not the residual, and averaging keeps more of it than
this programme assumed.** Scanning `sSigEj_G` 40x moves the gain-length and
saturation-power ratios not at all (0.9984/0.9980/0.9981 and 0.9922/0.9931/0.9934 at 0.01,
0.1, 0.4). Sharpening the ends to `sSigEj_G = 0.01` raises the in-band startup energy 31x
— that is CSE at the resonant wavelength — and the averaged mode reproduces it to 0.5%.
The claim "averaged mode discards CSE" needs narrowing: the in-band coherent start is the
fundamental bunching and the envelope equation carries it. What one envelope cannot carry
is the out-of-band part of the edge radiation, 2% of the total at `sSigEj_G = 0.01`. A
square-ended bunch is still untested.

**Early total power is meaningless, and how meaningless depends on the unaveraged mesh.**
The unaveraged field's in-band share at zbar 1.3 is 0.87, 0.70, 0.41 at n = 12, 24, 48 —
a finer mesh resolves more broadband spontaneous emission — so the total-power ratio reads
0.91, 0.70, 0.41 where the in-band ratio reads 1.05, 1.005, 0.996. The out-of-band share
is the unaveraged mesh's resolved bandwidth, not physics. Any SASE comparison has to be
band-limited, which is what `compare_sase.py` does.

**Cell size: the growth rate is insensitive, the saturated field is not.** Gain length
holds to 0.3% out to 8 wavelengths per cell, because the SASE bandwidth is only a few rho
and the spikes are ~200 wavelengths long. But the saturated in-band energy falls 0.8%,
1.0%, 2.1%, 5.8% at 1, 2, 4, 8 λr/cell and the spectral width 0.5%, 0.7%, 1.9%, 5.9%, the
loss being past saturation where the spectrum broadens. So 1-2 λr/cell stays the
recommendation; 4 is tolerable before saturation; 8 is not. One step per period is
converged, as for the seeded deck.

**Two mode-dependent beam differences found and characterised**, both benign and both
previously undocumented. `shuntBeam` (`macroparticle_generation/simple_electron_gen.f90`)
slides the beam to a tenth of a *field* cell above the mesh start, so the two modes put
the same realisation at z2 origins a fixed fraction of a wavelength apart — 0.0909 for
`lambdarPerCell = 1` against `nodesPerLambdar = 12`. Invisible to a seedless temporal-mesh
run, but it is 33 degrees of carrier phase, which alone puts 0.58 into a node-by-node
relative L2 whose real content is 0.09; `compare_sase.py` removes the global phase. And
the macroparticles are reordered to follow each mode's own field decomposition, so on more
than one rank the gathered dumps hold the same particles in a different order. Everything
else — count, weights, energies, relative z2 — is bit-identical at equal `iRandSeed` and
equal rank count, verified at 1 and 4 ranks.

**Helical agrees too; #141's 6.4% was the fit.** The harness fitted the gain length to
total power. An unaveraged helical run carries, besides the FEL light, a coherent near-DC
field over the slippage length at each bunch end, left by the abrupt undulator entrance:
it is there with the shot noise off, gone with `qUndEnds` on, independent of the mesh, and
still 23% of the power where the fit window opens. The total-power ratio therefore stalls,
0.9365, 0.9472, 0.9526, 0.9538 at n = 12, 24, 48, 96. Fitted in band, which is what the
harness now does, it is 0.9830, 0.9986, 1.0022, 1.0030, the same convergence as planar.
Planar fits move by under 0.0003, since the planar ripple is zero at whole periods, where
every write is taken.

**The A-term on SASE.** Zeroing it in the unaveraged solver at n = 96 moves the helical
gain-length ratio from 1.0030 to 1.0013 and saturation power from 0.9949 to 1.0000. In-band
energy at the end of the exponential regime goes from 0.950 to 0.977, so about half of that
difference remains unexplained. Five helical shots: spread 1.6%, paired difference 0.13%
against n = 24, same sign every shot.

Still open: 3D SASE, a second rho, square bunch ends, and the helical in-band remainder
above.

## W7 — Housekeeping

**Mostly done** — the `calcBuff` / exit-status, mesh-validation, and z2-local halo items
have landed on `dev`; `NBZ2_G` and a quick averaged benchmark remain open.

- **#128 (`calcBuff` and non-zero exit) — Done in PR #188 (`98cd74c`).** On a second buffer
  overrun in the same step `calcBuff` switches to the exact bound `floor(z2/dz2) + 2` (so
  no existing e2e goldens move), and an unrecoverable rearrangement returns `qOK = .false.`
  through `puffin_main` so `main.f90` finalises MPI and exits 1 (covered by
  `puffin_e2e_tests_short_redist`, `puffin_e2e_tests_failed_run`, and
  `puffin_failed_run_exit_status`). A separate 2-rank sensitivity to frequent
  redistribution (`~5e-8` in field), filed as #189, was a missing exchange of the field
  buffer after a redistribution or a diffraction step; with it fixed the short-buffer test
  runs on 2 ranks, beside `puffin_e2e_tests_every_redist`.
- **#140 (z2 mesh defaults & validation) — Done in PR #191 (`3cee03b`).** Keeps
  `lambdarPerCell = 1.0` default, warns once on root when `nodesPerLambdar` is explicitly
  set in averaged mode, and rejects sub-cell periodic meshes / temporal simple beams as
  well as `nz2 < 2` (periodic) or `< 3` (temporal).
- **#168 (automatic `iDiffHalo` for `qDiffLocal`) — Done in PR #192 (`257b746`).** Defaults
  `iDiffHalo = 0` (`max(20, ceil(4.5 sigma_z / dz2))`), with a 20-node floor for coarse
  averaged meshes and automatic fallback to global diffraction when the halo does not fit
  or an averaged band edge falls in the damped low band.
- **`NBZ2_G`** — still open (with #172). The z2 absorbing boundary is sized in *nodes*, not
  length, so it covers ~10x more of a coarse envelope mesh than of an unaveraged one
  (measured under W2: ~6% of the field absorbed over 20 periods against 0.45% unaveraged).
  Until it is settled, 3D averaged runs want `sBeta = 0`, which is what `deck3d.in` does.
- **The `qUnique = .false.` path on a periodic mesh** — see W4. Pre-existing, affects both
  solver modes, and bigger than the rest of this list. Filed as UKFELs/Puffin#132.
- **Benchmarks and defaults.** Scaled 3D averaged decks landed in PR #162; adding a quick
  averaged case to `run_benchmarks.py` is still open. The cheapest converged setting on the
  1D validation deck is `stepsPerPeriod = 1`, `lambdarPerCell = 1`; the 3D deck converges
  at `stepsPerPeriod = 2`, `lambdarPerCell = 1`.

---

## Where things stand

Done, in order of landing on `dev`:

1. **W1** — 1D mode written, validated and merged in #131.
2. **W2** — 3D (averaged natural focusing, diffraction carrier offset) merged in #134;
   17x faster than unaveraged at its default mesh, 126x against the converged mesh.
3. **W4** — compatibility guards, periodic/lattice/drift/chicane validation (#134), and
   per-particle `xi_j / p2_j` for detuned modules and tapers (#149).
4. **W5** — dump metadata, averaged-aware viz tools (#134), per-band power datasets &
   viz (#176), `plotPolarization` phase-wrap fix (#182), double-precision 3D power (#186),
   and handedness pinned to the undulator field (#187).
5. **W3** — field storage (`tFieldValues`, #139), general elliptical polarisation (#146),
   odd-harmonic bands (#148), `tAvgBand {freq, harm}` descriptor (#166), 3D harmonic
   diffraction e2e tests (#177), and first-order 3D even harmonics (#179, #181).
6. **W6, in part** — 1D planar SASE validated from shot noise past saturation (gain length
   to 0.16%, saturation power to 1.2%, spectral centre to 1e-5, bunching to 1.6%, at 44x
   the speed); 1D helical SASE validated against a refined reference (gain length to 0.3%,
   saturation power to 0.5%, #141 / PR #193); harmonic back-action measured (negligible);
   1D helical CSE benchmarked in open PR #163.
7. **W7, in part** — scaled 3D averaged benchmark decks (#162), `calcBuff` recovery and
   non-zero exit on failed rearrangement (#128 / PR #188), z2 mesh validation (#140 / PR
   #191), and automatic `iDiffHalo` for `qDiffLocal` (#168 / PR #192).

Open, tracked in GitHub issues:

1. **W7 housekeeping & release prep** — `NBZ2_G` node-count scaling (with #172),
   regenerating `shcse_big` and `clara_full` goldens after #169, #180 and #189 (#170, before the
   next `dev` -> `master` PR: the big test checks power to 1e-12), and a quick averaged
   case in `run_benchmarks.py`.
2. **W6 accuracy map** — `rho` scan for the ~1%
   planar residual (#130), A-term, 5th-harmonic gap, 3D SASE, and landing PR #163 (1D CSE).
3. **W3d / #155 follow-ups** — decide on paraxial $E_z$ for 3D even harmonics (#178),
   decide on strongly non-harmonic bands (#164), and remaining #155 parts (A3 real-valued
   carrier frequency; C independent z2 cell size per band).

Separately, and not part of this programme: **periodic meshes with fewer than two z2 nodes
per rank fail on `dev`** (see W4) — filed as UKFELs/Puffin#132. It affects the unaveraged
solver too, and it is what stands between averaged mode and a single-cycle periodic run on
more than one rank. Left to `dev` rather than carried here, since fixing it means changing
shared parallel code that the unaveraged e2e goldens depend on.

## What would change the picture

Honest limits of what has been shown, rather than open tasks:

- **SASE is validated in 1D (planar, then helical in #141), and that changed the picture rather than confirming it.**
  Planar, from shot noise, past saturation: gain length to 0.16%, saturation power to 1.2%,
  spectral centre to 1e-5, bunching to 1.6% against the unaveraged solver at
  `nodesPerLambdar = 48` — see W6. Three things in this list were wrong. The two solvers do
  not merely agree statistically, they stay the *same shot* (overlap 0.9999 through the
  exponential regime), so the ensemble was a check rather than the measurement. Averaging
  does not discard coherent spontaneous emission wholesale: the in-band coherent start is
  the fundamental bunching and the envelope equation has it, verified where sharpening the
  bunch ends raised the startup energy 31x and the two modes tracked it to 0.5%. And SASE
  is *less* cell-size sensitive than the seeded deck, not more — its bandwidth is a few rho
  and its spikes are hundreds of wavelengths long, so the growth rate holds to 0.3% even at
  8 wavelengths per cell. What SASE did expose is that the saturated field, not the growth
  rate, is what a coarse envelope mesh loses.
- **Every 3D validation is seeded, noise-free, and flat-top** (helical, plane-pole,
  elliptical, detuned lattices, and periodic 2nd-harmonic decks), and so is every 1D
  validation except planar and helical SASE (plus 1D helical CSE in open PR #163). 3D SASE
  has not been run, nor has a second rho (#130).
- **The unaveraged reference is itself still drifting** wherever these residuals are quoted.
  At `nodesPerLambdar = 48` the SASE gain length still moves 0.4% per mesh halving, so the
  0.16% is a limit approached, not a converged value — the same caveat the seeded study's
  ~1% planar remainder carries, and the two are the same size.
- **Undulator ends are untested in 3D and across modules.** `getAvgEnvelope` uses the `by`
  ramp (2 periods) for both components, while PR #184 (#147 part 1) changed the helical
  `bx` / `bz` x-component ramps to symmetric 1-period ramps (still a different duration
  from `by`), and the 3D DC filter phase (#147 part 2) remains open.
- **Saturation is not validated, and should not be expected to agree.** The 3D deck is run
  far enough to start rolling over precisely so the divergence is visible in the series.
