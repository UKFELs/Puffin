# Puffin

Fortran FEL (Free Electron Laser) simulation code.

## Git workflow

`dev` is the base branch, both here (`origin`, mightylorenzo/Puffin) and
upstream (`upstream`, UKFELs/Puffin). Always sync from and branch off `dev`:

```
git fetch upstream
git checkout dev
git merge upstream/dev    # or: git rebase upstream/dev
git checkout -b my-feature
```

Open pull requests against `dev`, never `master`. `master` upstream is only
updated by periodic merges from `dev` at release points, so do not branch off
it, target it, or sync to it for normal work.

## Build & Test

- Build: `make -j4 -C build/`
- Tests: `ctest --output-on-failure --test-dir build/`
- Two test suites: `puffin_basic_tests` (unit) and `puffin_e2e_tests`/`puffin_e2e_tests_1d_taper`/`puffin_e2e_tests_3d`/`puffin_e2e_tests_3d_slow` (MPI integration tests)
- `puffin_e2e_tests_3d_long_redist`/`puffin_e2e_tests_3d_long_redist_1rank` (clara_test with a z2 buffer longer than its periodic mesh, on 2 ranks and 1, against the clara_test golden; `puffin_e2e_tests_serial_3d_long_redist` in a serial build)
- `puffin_e2e_tests_avg_single_cell` (averaged run on a single-cell periodic mesh, 1 rank or serial, against a 4-cell reference made on 2 ranks)
- `puffin_e2e_tests_short_redist` (f1main with too short a z2 buffer) and `puffin_e2e_tests_every_redist` (f1main redistributing the parallel field after every step), both on 2 ranks against the f1main golden, and `puffin_e2e_tests_failed_run`/`puffin_failed_run_exit_status` (a run that gives up must return `qOK = .false.`/exit non-zero)
- Large `sRedistLen`, so that the z2 buffer is clamped at the end of the mesh (UKFELs/Puffin#196): `puffin_e2e_tests_long_redist` (f1main, 2 ranks) and `_long_redist_1rank`, `puffin_e2e_tests_diff_smooth_rs_long_redist` (3D), and `puffin_e2e_tests_pol_helical_lose_back` (clamped only once the undulator starts). Each uses the golden of the deck it is derived from
- Polarisation and averaged-mode e2e: `puffin_e2e_tests_{pol_helical,pol_elliptical,avg_planar,avg_helical,avg_elliptical}_ends`, one small 1D deck each, all configured from `test/testMPIIntegrationPolarisation.pf.in` (regeneration note there)
- E2E tests verify numerical results to 1e-10 tolerance (bit-exact)

### Slow and big tests — off by default

Do NOT enable the `PUFFIN_SLOW_TESTS` or `PUFFIN_BIG_TESTS` CMake options
during normal development, and do not run those test suites by default. They
are expensive: the slow tests run the full CLARA 17-module lattice (~30s, ~750
HDF5 dumps), and the big tests use an 85x85x5780 field mesh (~9–12GB RAM and
~9 min at 6 ranks). Both default to OFF — leave them that way, and only
configure with them ON when the user explicitly asks for them.

Pull requests into `master` (releases from `dev`) are the exception: CI runs
the slow test itself, and the `hpc-evidence` check requires the big test to
have been run on an HPC machine and posted to the PR. See
`scripts/hpc-tests/README.md`.

### Serial (non-MPI) builds

`-DENABLE_PARALLEL=OFF` builds an executable that runs directly, with no
`mpirun` and no MPI, FFTW3-MPI or parallel-HDF5 dependency. It is numerically
identical to `mpirun -n 1` of the parallel build. The switch works by compiling
one of `puffin/lib/backends/mpi/` or `puffin/lib/backends/serial/`, which define
the same module names (`mpi`, `puffin_fftw3`, `puffin_h5_par`) with one-rank
semantics — no call site in the physics, setup or IO code differs between the
two modes, and there are no preprocessor conditionals. When adding a new MPI
call, add its one-rank meaning to `backends/serial/mpi_serial.f90` too, or the
serial build stops compiling. See `doc/SERIAL_BUILD.md`.

A serial build runs `puffin_basic_tests`, `puffin_e2e_tests_serial`,
`puffin_e2e_tests_serial_long_redist`, `puffin_e2e_tests_serial_lose_back`,
`puffin_e2e_tests_serial_3d_long_redist` and `puffin_e2e_tests_avg_single_cell`;
the `@mpitest` suites are built only for a parallel configure.

### Sandboxed test runs

The MPI-based e2e test targets can spuriously segfault or report "insufficient
processes" when run inside a sandboxed shell — the sandbox interferes with
MPI's inter-process communication (shared memory / sockets). If an e2e test
fails, re-run it with the sandbox disabled before concluding it's a real
failure or regression. `puffin_basic_tests` (no MPI) is unaffected and safe
to run sandboxed.
