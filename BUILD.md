# How to Install

The source code is hosted [here](https://github.com/UKFELs/Puffin).

## Building from source

Puffin is written in modern fortran, uses MPI for parallelism, and the post-processing scripts are in Python, using pytables and numpy. Puffin can be built using CMake. It requires the parallel (MPI) versions of the FFTW and HDF5 libraries — or, with `-DENABLE_PARALLEL=OFF`, the serial versions and no MPI at all; see [Serial builds](#serial-builds-no-mpi) below. 

The below guide is for use on linux and other *nix environments. It has been built on numerous HPC clusters and large servers. On Mac OS, Homebrew can be used to install MPI, a Fortran compiler, hdf5 and fftw. In the past Puffin has been built on Windows by way of both Cygwin and WSL.


### Getting Puffin

Fetch Puffin from the repo: here we'll copy it to `/home/user/gitroot/puffin/src`. To clone from Github, do

```sh
git clone git@github.com:UKFELs/Puffin.git /home/user/gitroot/puffin/src
```


### General instructions for building 

To build Puffin you will need parallel hdf5 and fftw3 libs already installed. If you're installing on a system with different compilers, you'll need to make sure these libraries are built with the same build chain as you're going to use for Puffin.

Then build using CMake in the usual way - here we're using a dedicated build directory and install location a level up from the source:
```sh
cmake -B ../build .
cmake --build ../build
cmake --install ../build --prefix ../install
```

Puffin uses PFUnit for testing. If you want to run tests, you can modify the above instructions like so:
```sh
cmake -B ../build -DENABLE_TESTING=TRUE -DCMAKE_PREFIX_PATH='/path/to/pfunit/installed' .
cmake --build ../build
cmake --build ../build --target test
cmake --install ../build --prefix ../install
```

### Serial builds (no MPI)

Puffin can also be built without MPI at all:

```sh
cmake -B ../build-serial -DENABLE_PARALLEL=OFF .
cmake --build ../build-serial
../build-serial/puffin/puffin my_deck.in     # run it directly, no mpirun
```

This needs only serial FFTW3 and HDF5, and produces an executable that is
numerically identical to `mpirun -n 1` of the parallel build. It is meant for
debugging, profiling and machines without MPI, not for production runs — a
serial build puts all the work and all the memory on one core. See
[doc/SERIAL_BUILD.md](doc/SERIAL_BUILD.md) for what it guarantees and how it is
put together.

#### Optional test tiers

The default test run is quick. Two heavier integration tests are opt-in, because
they are too expensive to sit in a routine build:

| Option | Test | Cost |
| --- | --- | --- |
| `-DPUFFIN_SLOW_TESTS=ON` | full CLARA 17-module lattice | ~30 s, ~750 HDF5 dumps |
| `-DPUFFIN_BIG_TESTS=ON` | shortCSE on an 85x85x5780 mesh | ~9 min, 9-12 GB RAM, ~1.3 GB written |

They are labelled `slow` and `slow;big` respectively, so you can pick a tier:

```sh
ctest --test-dir ../build -LE slow    # the default quick suite only
ctest --test-dir ../build -L big      # just the big one
```

The big test defaults to 6 MPI ranks — the performance-core count of the machine
it was calibrated on — and `-DPUFFIN_BIG_TEST_PES=N` changes it, matching `npes=`
in `test/testMPIIntegration3DBig.pf`. Its memory per rank scales as roughly 1/N,
so lowering the rank count raises the per-rank footprint: at 2 ranks it needs
1.8 GB each and takes some 40 minutes.

#### Linting

Two checks, both opt-in locally and both run on every pull request:

- `-DENABLE_LINT=ON` adds `-Wall -Wextra` to the compile. The warnings it
  deliberately leaves off are explained in [doc/LINT_NOTES.md](doc/LINT_NOTES.md).
  The PR build reports the warnings (a count in the job summary, and inline
  annotations in the files the PR changes) but does not fail on them, because
  the tree still carries legacy ones.
- `make lint` runs the [fortitude](https://github.com/PlasmaFAIR/fortitude)
  static analyser over `puffin/`, with the settings in `fortitude.toml`. Install
  it with `pip install fortitude-lint` before running cmake. The PR build pins the
  version it uses (`FORTITUDE_VERSION` in `.github/workflows/build.yml`) and
  **fails on any violation**. Many of them can be fixed with
  `fortitude check --fix puffin`.

### Install dependencies using conda-forge

Installing dependencies via conda-forge is simple and fast, and consistent across different systems. First create the puffin environment, installing compilers and libs, and then activate it:
```sh
conda create -y -n puffin compilers openmpi hdf5=*=mpi_openmpi* fftw=*=mpi_openmpi* cmake doxygen
conda activate puffin
```
Or, equivalently, and including the Python packages the post-processing and the
field viewers in `utilities/pyPlotting` need:
```
conda env create -f environment.yml
conda activate puffin
```
Note that `h5py` is pinned to the `mpi_openmpi` build so that it resolves against the same parallel HDF5 as the solver; letting conda pick freely can pull in a serial HDF5 and replace the one the build links against. When adding the Python packages to an environment that already builds, `--freeze-installed` stops the solver touching the toolchain.

Unfortunately, PFUnit is not (yet) distributed on conda-forge, so you'll still have to build it yourself if you want tests to run.


### Common issues

HPC clusters are unique beasts, and compilation problems vary significantly from machine-to-machine. Here are some issues encountered:

1. Sometimes CMake does not pick up the environment variables which set which compilers to use. These can be explicitly set by doing:

```sh
cmake -DMPI_C_COMPILER=$MPICC -DMPI_CXX_COMPILER=$MPICXX -DMPI_FORTRAN_COMPILER=$MPIFC -DENABLE_PARALLEL:BOOL=TRUE -DCMAKE_INSTALL_PREFIX:PATH=/path/to/puffin-install ...etc
```
where `$MPICC` *etc* should be pointing to your MPI C/Fortran compilers. Also, sometimes setting the following environment variables for the MPI C and Fortran compilers helps:
```sh
export CC=mpicc
export CXX=mpicxx
export F90=mpif90
export F77=mpif90
export F9X=mpif90
export FC=mpif90
export MPICC=mpicc
export MPICXX=mpicxx
export MPIF90=mpif90
export MPI_CXX=mpicxx
...etc
```

2. If CMake can't find the parallel libs, the HDF5_ROOT option hints at where to find your HDF5 install if it's having trouble finding it. For example, on Mac OS using dependencies installed with Homebrew, this is needed, and the MPI HDF5 variant is in `/usr/local/opt/hdf5-parallel`, so for the initial cmake call you would do:
```sh
cmake -DENABLE_PARALLEL:BOOL=TRUE -DCMAKE_INSTALL_PREFIX:PATH=/home/user/gitroot/puffin/install -B /home/user/gitroot/puffin/build -DHDF5_ROOT=/path/to/hdf5-parallel /home/user/gitroot/puffin/src
```

3. Speaking of Mac OS, you will see in the CMake logs which compilers have been identified. On Mac with Homebrew, we sometimes see mixups between the Apple C compiler and the Homebrew-installed gcc compiler. To resolve, set `CMAKE_C_COMPILER` and `CMAKE_CXX_COMPILER` options in that initial `cmake` command - e.g. `-DCMAKE_C_COMPILER:FILEPATH=/usr/local/bin/gcc-15` and `-DCMAKE_CXX_COMPILER:FILEPATH=/usr/local/bin/g++-15`. 

4. Depending on your setup, the OpenMP flags may be picked up by CMake and added to the compile flags, but not the link flags. When `make`ing, this results in successful individual compilation of modules, but it will fail at the link stage complaining about not being able to recognise OpenMP commands (which will have the form \*omp\* *e.g.* the name of one is omp_get_num_threads). To fix this, you need to modify the file `/where/you/ran/cmake/source/CMakeFiles/puffin.dir/link.txt`, and add the OpenMP flag for your compiler, usually `-fopenmp` for gfortran, next to the `-O3` flag. Then do `make` again (then `make install`).

5. If you have built hdf5 yourself (see section on building hdf5 and fftw below), then you may find that everything compiles and links, but when you run it says that it can't find the shared hdf5 libraries, usually called something like `libhdf5_fortran.so.10`. You'll need to add the built hdf5 libs to your LD_LIBRARY_PATH (which should be located in the `lib` subdirectory of the top-level of the built hdf5). So do 
```sh
export LD_LIBRARY_PATH=$LD_LIBRARY_PATH:/path/to/shared/hdf5/lib/directory/
```

6. **Slow parallel HDF5 writes with OpenMPI 3.x / 4.x on distributed filesystems:** Recent OpenMPI versions default to `ompio` for MPI-I/O, which can make full parallel HDF5 dumps very slow on shared/distributed filesystems (MPICH / Intel MPI use `romio` and are unaffected). Switching OpenMPI back to `romio` works around it (see UKFELs/Puffin#87):
```sh
export OMPI_MCA_io=^ompio
export OMPI_MCA_fs_ufs_lock_algorithm=3
```
or pass `--mca io ^ompio --mca fs_ufs_lock_algorithm 3` to `mpirun`.

## Building HDF5 and FFTW3 manually

If running on a HPC machine, you'll likely have admins maintaining these libraries. On local machines for 1D runs or smaller 3D runs, it'll usually be easier to install these libraries via the distribution's package manager. However, if you really need to, for total control, you can build and install these yourself from source.

NOTE: THE BEST DOCUMENTATION FOR INSTALLING FFTW AND HDF5 ARE IN THOSE PROJECTS THEMSELVES. THE BELOW IS JUST A BRIEF OVERVIEW.

In the simplest form, hdf5 can be built by first downloading and unzipping the source from e.g. [here](https://www.hdfgroup.org/downloads/hdf5/source-code/). Then, going into the unzipped hdf5 source directory, one can do:

```sh
./configure --enable-parallel --enable-fortran --prefix=/home/users/username/bin/hdf5/build
make
make install
```

where the destination specified by `prefix` is the destination the built libraries and header files will be installed to. 

Similarly for fftw3, the libraries can be built after extracting the source and moving into the top-level source directory by doing 

```sh
./configure --prefix=/home/users/username/bin/fftw3/build --enable-mpi --enable-openmp
make
make install
```

where, again, the `prefix` specifies where the built library will be placed.

Often, it is required to specify the compilers to be used by the packages. For example, it is common on HPC machines that there will be multiple compilers, which can be loaded into your working environment with use of a `module` command. If the following envirnment variables are not already configured by your system (*e.g.* after doing a `module load` to load the compilers on your HPC machine) (try `echo $MPICC` to print to screen to see if/how `MPICC` is specified), then specifying the environment variables by hand to point to the compilers is sometimes needed:

```sh
export CC=mpicc
export CXX=mpicxx
export F90=mpif90
export F77=mpif90
export F9X=mpif90
export FC=mpif90
export MPICC=mpicc
export MPICXX=mpicxx
export MPIF90=mpif90
export MPI_CXX=mpicxx
```

Sometimes the parallel C compiler is `mpiicc` rather than `mpicc`, and the parallel Fortran compiler is `mpiifort` - please check this yourself. Sometimes you may need to give the full path to the compiler, depending on how your system is setup! *e.g.* you may need:

```sh
export CC=/path/to/mpiicc
```
*etc.*

Environment variables can also be specified in the `configure` call in each case. So, for hdf5, do:

```sh
CC=/path/to/mpicc FC=/path/to/mpif90 F90=/path/to/mpif90 F77=/path/to/mpif90 ./configure --enable-parallel --enable-fortran --prefix=/home/users/username/bin/hdf5/build
```

and for fftw3, do *e.g.*

```sh
./configure --prefix=/home/users/username/bin/fftw3/build MPICC=mpiicc --enable-mpi --enable-openmp
```

will tell the configure routines to use the specified compilers.
