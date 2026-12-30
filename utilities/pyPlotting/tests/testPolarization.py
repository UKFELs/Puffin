# Copyright (c) 2012-2026, University of Strathclyde
# Authors: Lawrence T. Campbell
# License: BSD-3-Clause

"""Checks plotPolarization.py's field helpers against known states.

Each case builds a field whose polarisation is known analytically, hands it
to the helpers, and checks the Stokes parameters and the reconstructed
ellipse that come back. The three states pin the whole map down between
them: helical is circular, a planar run is linear along x, and equal
envelopes are linear at 45 degrees, which is the only one of the three that
distinguishes P2 from P3.

The unaveraged path is checked to read its two components verbatim, since
this script's fix has to leave unaveraged output alone.

A further section takes physical fields (circular, diagonal linear, and
elliptical at non-quarter-cycle phases), expresses each in both dump layouts,
and checks that the two branches agree pointwise on Stokes parameters and
handedness. The magnitude checks above cannot see handedness: |P3| = 1 says
circular, not which way round.

Agreeing, both could still be consistently backwards, so the last section
starts from the magnetic field of a helical undulator and follows it, by way
of the Lorentz force, to the sign of P3 (#143). test/testHandedness.pf does
the same with the solver's own equations, and so shows that its dumps hold
the field assumed here.

Run it directly; it needs only numpy. See README.md.
"""

import sys

import numpy

import fakeDump

fakeDump.stubPlottingImports()
pp = fakeDump.importPlotting('plotPolarization')

ck = fakeDump.Checker()

NZ = 64
rng = numpy.random.default_rng(7)
amp = 1.0 + rng.random(NZ)                      # varying amplitude along z2
psi = rng.uniform(-numpy.pi, numpy.pi, NZ)      # varying envelope phase
Ax = amp * numpy.exp(1j * psi)


def stokes(h5):
    """The normalised Stokes parameters, as the script's main block forms them."""
    magx, phasex = pp.getMagPhaseEnvelope(h5, 0, 0, 0)
    magy, phasey = pp.getMagPhaseEnvelope(h5, 0, 0, 1, qNegate=True)
    s0 = numpy.maximum(magx**2 + magy**2, 1e-99)
    s1 = magx**2 - magy**2
    s2 = 2 * magx * magy * numpy.cos(phasex - phasey)
    s3 = 2 * magx * magy * numpy.sin(phasex - phasey)
    return magx, magy, s1 / s0, s2 / s0, s3 / s0


print('layout detection')
helical = fakeDump.envelopeDump(Ax, 1j * Ax)
ck.check('averaged two-envelope -> nFieldComp 2',
         pp.readFieldLayout(helical)[0], 2, tol=0)
ck.check('averaged two-envelope -> qAveraged',
         float(pp.readFieldLayout(helical)[1]), 1.0, tol=0)
resolved = fakeDump.resolvedDump(numpy.zeros(NZ))
ck.check('unaveraged -> nFieldComp 1',
         pp.readFieldLayout(resolved)[0], 1, tol=0)
ck.check('unaveraged -> not averaged',
         float(pp.readFieldLayout(resolved)[1]), 0.0, tol=0)
ck.check('dump with no runInfo -> unaveraged single pair',
         pp.readFieldLayout(fakeDump.Dump(numpy.zeros((1, 1, NZ, 2))))[0], 1,
         tol=0)
ck.check('averaged single envelope -> qAveraged',
         float(pp.readFieldLayout(fakeDump.envelopeDump(Ax))[1]), 1.0, tol=0)

print('helical, Atilde_y = i Atilde_x  (expect circular)')
magx, magy, s1, s2, s3 = stokes(helical)
ck.check('|Atilde_x| recovered', magx, amp)
ck.check('|Atilde_y| = |Atilde_x|', magy, amp)
ck.check('s1/s0 = 0  (no linear x-y imbalance)', s1, 0.0)
ck.check('s2/s0 = 0  (no diagonal component)', s2, 0.0)
ck.check('|s3/s0| = 1  (fully circular)', numpy.abs(s3), 1.0)

print('helical ellipse reconstruction')
ax, ay = pp.polarisationSamples(helical, 0, 0, NZ, 2, nPhase=64)
r2 = (ax**2 + ay**2).reshape(NZ, 64)
ck.check('|A|^2 constant over carrier phase',
         r2.std(axis=1) / r2.mean(axis=1), 0.0)
ck.check('circle radius = |Atilde_x|', numpy.sqrt(r2.mean(axis=1)), amp)

print('planar, Atilde_y = 0  (expect linear along x)')
planar = fakeDump.envelopeDump(Ax, numpy.zeros(NZ, dtype=complex))
magx, magy, s1, s2, s3 = stokes(planar)
ck.check('|Atilde_y| = 0', magy, 0.0, tol=0)
ck.check('s1/s0 = 1  (fully linear, x)', s1, 1.0)
ck.check('s2/s0 = 0', s2, 0.0)
ck.check('s3/s0 = 0', s3, 0.0)
ax, ay = pp.polarisationSamples(planar, 0, 0, NZ, 2, nPhase=16)
ck.check('ellipse collapses onto the x axis', ay, 0.0, tol=0)
# 16 samples of the carrier phase do not land exactly on the peak, so the
# sampled extent falls a little short of the envelope's amplitude.
ck.check('x extent reaches |Atilde_x|', numpy.max(numpy.abs(ax)),
         numpy.max(amp), tol=2e-2)

print('linear at 45 degrees, Atilde_y = Atilde_x')
magx, magy, s1, s2, s3 = stokes(fakeDump.envelopeDump(Ax, Ax))
ck.check('s1/s0 = 0', s1, 0.0)
ck.check('|s2/s0| = 1  (fully linear, diagonal)', numpy.abs(s2), 1.0)
ck.check('s3/s0 = 0', s3, 0.0)

print('unaveraged path unchanged')
comp0 = numpy.cos(numpy.linspace(0, 20, NZ))
comp1 = numpy.sin(numpy.linspace(0, 20, NZ))
ax, ay = pp.polarisationSamples(fakeDump.resolvedDump(comp0, comp1),
                                0, 0, NZ, 1)
ck.check('component 0 read verbatim', ax, comp0, tol=0)
ck.check('component 1 read verbatim', ay, comp1, tol=0)

print('the two layouts agree on handedness')
# One physical field, expressed both ways, through both of the script's
# branches. The sign of P3 is the handedness, and the magnitude checks above
# cannot see it: |P3| = 1 says circular, not which way round.
#
# A_x = cos(psi), A_y = sin(psi) with psi = z2/(2 rho) the carrier. Averaged
# that is Atilde = (1, i), since Re[i e^{-i psi}] = sin psi. Unaveraged it is
# the resolved pair (A_x, -A_y).
RHO = 0.005
LAMR = 4.0 * numpy.pi * RHO
NPERWAVE, NWAVE = 24, 8
NZH = NPERWAVE * NWAVE + 1
z2 = numpy.linspace(0.0, NWAVE * LAMR, NZH)
carrier = z2 / (2.0 * RHO)

avgDump = fakeDump.envelopeDump(numpy.ones(NZH, dtype=complex),
                                numpy.full(NZH, 1j), z2=z2)
_, _, s1a, s2a, s3a = stokes(avgDump)
ck.check('averaged: s1/s0 = 0', s1a, 0.0)
ck.check('averaged: s2/s0 = 0', s2a, 0.0)
# Signed, not |.|: this is the handedness the averaged reader reports, and it
# is the same at every node.
ck.check('averaged: s3/s0 = -1 everywhere (one handedness)', s3a, -1.0)

unavgDump = fakeDump.resolvedDump(numpy.cos(carrier), -numpy.sin(carrier),
                                  z2=z2)
pp.nz = NZH          # getMagPhase reads the node count from module scope
magxu, phasexu = pp.getMagPhase(unavgDump, RHO, 0, 0, 0)
magyu, phaseyu = pp.getMagPhase(unavgDump, RHO, 0, 0, 1)
s0u = numpy.maximum(magxu**2 + magyu**2, 1e-99)
s1u = (magxu**2 - magyu**2) / s0u
s2u = 2 * magxu * magyu * numpy.cos(phasexu - phaseyu) / s0u
s3u = 2 * magxu * magyu * numpy.sin(phasexu - phaseyu) / s0u

# Everything below is on the interior: getMagPhase's amplitude is a running
# RMS over one resonant wavelength, and its window clamps at both ends of the
# array, so the outermost wavelength is not a fair comparison. Inside that,
# the amplitude is exact to machine precision, while recovered phase has
# O(sqrt(eps_mach)) (~few 1e-8) error at peaks and troughs (+-1) of any
# sinusoid where arccos has vertical tangents; that enters a Stokes component
# linearly wherever its derivative with respect to phase is non-zero.
interior = slice(NPERWAVE, -NPERWAVE)
ck.check('unaveraged: |Atilde_x| recovered', magxu[interior], 1.0)
ck.check('unaveraged: |Atilde_y| recovered', magyu[interior], 1.0)
ck.check('unaveraged: s1/s0 = 0', s1u[interior], 0.0)
ck.check('unaveraged: s2/s0 = 0', s2u[interior], 0.0, tol=1e-6)
ck.check('unaveraged: s3/s0 = -1 everywhere (same handedness)',
         s3u[interior], -1.0)

print('the two layouts agree on diagonal linear (P2 sign and wrap)')
# Quarter-cycle phase offset (A_x = A_y = sin(carrier), so Atilde = (i, i))
# exercises negative invcos - z2cyclic on both components and catches
# phase-reflection flips in P2 as well as P3.
diagEnv = numpy.full(NZH, 1j)
_, _, s1da, s2da, s3da = stokes(fakeDump.envelopeDump(diagEnv, diagEnv, z2=z2))
ck.check('averaged diagonal: s2/s0 = -1 everywhere', s2da, -1.0)
diagUnavg = fakeDump.resolvedDump(numpy.sin(carrier), -numpy.sin(carrier),
                                  z2=z2)
magxd, phasexd = pp.getMagPhase(diagUnavg, RHO, 0, 0, 0)
magyd, phaseyd = pp.getMagPhase(diagUnavg, RHO, 0, 0, 1)
s0d = numpy.maximum(magxd**2 + magyd**2, 1e-99)
s1du = (magxd**2 - magyd**2) / s0d
s2du = 2 * magxd * magyd * numpy.cos(phasexd - phaseyd) / s0d
s3du = 2 * magxd * magyd * numpy.sin(phasexd - phaseyd) / s0d
ck.check('unaveraged diagonal: phase_x constant (3pi/2)',
         phasexd[interior], 1.5 * numpy.pi, tol=1e-6)
ck.check('unaveraged diagonal: phase_y constant (pi/2)',
         phaseyd[interior], 0.5 * numpy.pi, tol=1e-6)
ck.check('unaveraged diagonal: s1/s0 matches averaged',
         s1du[interior], s1da[interior])
ck.check('unaveraged diagonal: s2/s0 matches averaged pointwise',
         s2du[interior], s2da[interior])
ck.check('unaveraged diagonal: s3/s0 matches averaged pointwise',
         s3du[interior], s3da[interior], tol=1e-6)

print('the two layouts agree on elliptical at general grid-aligned phases')
# Non-quarter-cycle phases (pi/6 and 5pi/6, multiples of 2pi/NPERWAVE so peaks
# and troughs still land on grid nodes) avoid quarter-cycle symmetries and test
# simultaneous non-zero P2 (= +1/2) and P3 (= +sqrt(3)/2, opposite handedness).
phix = numpy.pi / 6.0
phiy = 5.0 * numpy.pi / 6.0
ellipAvg = fakeDump.envelopeDump(numpy.full(NZH, numpy.exp(-1j * phix)),
                                 numpy.full(NZH, numpy.exp(-1j * phiy)),
                                 z2=z2)
_, _, s1ea, s2ea, s3ea = stokes(ellipAvg)
ck.check('averaged elliptical: s2/s0 = +1/2', s2ea, 0.5)
ck.check('averaged elliptical: s3/s0 = +sqrt(3)/2',
         s3ea, numpy.sqrt(3.0) / 2.0)
ellipUnavg = fakeDump.resolvedDump(numpy.cos(carrier + phix),
                                   -numpy.cos(carrier + phiy), z2=z2)
magxe, phasexe = pp.getMagPhase(ellipUnavg, RHO, 0, 0, 0)
magye, phaseye = pp.getMagPhase(ellipUnavg, RHO, 0, 0, 1)
s0e = numpy.maximum(magxe**2 + magye**2, 1e-99)
s1eu = (magxe**2 - magye**2) / s0e
s2eu = 2 * magxe * magye * numpy.cos(phasexe - phaseye) / s0e
s3eu = 2 * magxe * magye * numpy.sin(phasexe - phaseye) / s0e
ck.check('unaveraged elliptical: phase_x constant (pi/6)',
         phasexe[interior], phix, tol=1e-6)
ck.check('unaveraged elliptical: phase_y constant (11pi/6)',
         phaseye[interior], phiy + numpy.pi, tol=1e-6)
ck.check('unaveraged elliptical: s1/s0 matches averaged',
         s1eu[interior], s1ea[interior])
ck.check('unaveraged elliptical: s2/s0 matches averaged pointwise',
         s2eu[interior], s2ea[interior], tol=1e-6)
ck.check('unaveraged elliptical: s3/s0 matches averaged pointwise',
         s3eu[interior], s3ea[interior], tol=1e-6)

print('handedness, from the undulator field')


def helicalLight(bxSign):
    """(A_x, A_y) radiated on axis by an electron in a helical undulator.

    The undulator is bfields.f90's 'helical' type, bx = cos(zbar/2rho) and
    by = sin(zbar/2rho), with bx reversed if bxSign is -1. An electron going
    along +z feels -e v x B, which is along (by, -bx), and p is the integral
    of that less its mean. The light at z2 is laid down by the electron as it
    passes, a wavelength per period, along p: at resonance A(z2) goes as p at
    zbar = z2.
    """
    fx, fy = numpy.sin(carrier), -bxSign * numpy.cos(carrier)
    dc = carrier[1] - carrier[0]
    out = []
    for f in (fx, fy):
        p = numpy.concatenate(
            ([0.], numpy.cumsum(0.5 * dc * (f[1:] + f[:-1]))))
        out.append(p - numpy.mean(p[:-1]))       # over whole periods
    return out


def envelopeOf(a):
    """The (peak) envelope of a, a = Re[env exp(-i carrier)]."""
    env = 2. * numpy.mean((a * numpy.exp(1j * carrier))[:-1])
    return numpy.full(NZH, env)


# The 'helical' undulator turns its light from x towards y as z2, and so time
# at a fixed point, increases: positive helicity, right-handed to the IEEE and
# left-handed in optics. The scripts take the phase of the stored -A_y, which
# makes that P3 = -1.
for bxSign, want, name in ((1., -1., 'helical'), (-1., 1., 'opposite helix')):
    lightX, lightY = helicalLight(bxSign)
    sense = lightX[:-1] * lightY[1:] - lightY[:-1] * lightX[1:]
    ck.check(name + ': light turns with the undulator field',
             numpy.sign(sense), bxSign, tol=0)

    envX, envY = envelopeOf(lightX), envelopeOf(lightY)
    ck.check(name + ': B_y / B_x', envY / envX, 1j * bxSign)
    _, _, _, _, s3h = stokes(fakeDump.envelopeDump(envX, envY, z2=z2))
    ck.check(name + ', averaged: signed s3/s0', s3h, want)

    light = fakeDump.resolvedDump(lightX, -lightY, z2=z2)
    magxh, phasexh = pp.getMagPhase(light, RHO, 0, 0, 0)
    magyh, phaseyh = pp.getMagPhase(light, RHO, 0, 0, 1)
    s3h = (2 * magxh * magyh * numpy.sin(phasexh - phaseyh)
           / numpy.maximum(magxh**2 + magyh**2, 1e-99))
    ck.check(name + ', unaveraged: signed s3/s0', s3h[interior], want)

sys.exit(ck.report())
