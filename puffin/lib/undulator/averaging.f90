! Copyright 2012-2018, University of Strathclyde
! Authors: Lawrence T. Campbell
! License: BSD-3-Clause

!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Period-averaged (SVEA) electron-field coupling, for the opt-in averaged
!> solver mode (qAveraged).  The mode is experimental: it has been validated
!> against the unaveraged solver only for the cases in
!> benchmark/averaged/README.md.
!>
!> Puffin normally resolves the radiation carrier on the z2 mesh and the
!> undulator quiver in the electron equations.  In averaged mode the field
!> arrays hold slowly varying envelopes instead, one per Cartesian component,
!>
!>     A_x = sqrt(2) Re[ B_x exp(-i z2/2rho) ],    A_y = sqrt(2) Re[ B_y exp(-i z2/2rho) ],
!>
!> component 1 = B_x, component 2 = B_y, and pperp holds only its slow part:
!> the quiver is carried analytically and averaged over an undulator period.
!> The sqrt(2) makes |B_c|^2 the period average of A_c^2, so |B_x|^2 + |B_y|^2
!> is the period-averaged |A_perp|^2 and the power diagnostics need no factor.
!> Both helicities of the resonant field live at the same carrier in this
!> basis - A_perp = A_x - i A_y holds (B_x - i B_y)/sqrt(2) at exp(-i z2/2rho)
!> and the conjugate of (B_x + i B_y)/sqrt(2) at exp(+i z2/2rho) - so any
!> undulator and any seed polarisation is represented.
!>
!> With bx = cx cos(theta_w), by = cy sin(theta_w), theta_w = zbar/2rho, the
!> quiver is
!>
!>     px = -alpha cy cos(theta_w),    py = -alpha cx sin(theta_w),
!>
!> and the electrons couple to the field only through Re[pperp conj(A_perp)]
!> = px A_x + py A_y, which does not mix x and y.  That is why the Cartesian
!> basis is the one to integrate in: each component has its own coupling.
!>
!> Averaging over a period, including the figure-of-eight jitter in z2 and so
!> in the phase theta_j = (zbar - z2_j)/2rho = thetabar_j - xi_j sin(2 theta_w), with
!>
!>     xi_j = (1 + eta p2_j)^3 aw^2 alpha^2 (cy^2 - cx^2)/2 / (4 eta gamma_r^2 Gamma_j^2 p2_j)
!>
!> (signed: it follows cy^2 - cx^2), turns the quiver into one effective
!> resonant momentum per macroparticle and component,
!>
!>     q_x = -(alpha cy / sqrt(2)) [J0(xi) - J1(xi)] exp(-i thetabar),
!>     q_y = -i (alpha cx / sqrt(2)) [J0(xi) + J1(xi)] exp(-i thetabar),
!>
!> and <p . A> = Re sum_c q_c conj(B_c).  The averaged system is the
!> unaveraged one with pperp replaced by q_c and A_perp by B_c, component by
!> component, in BOTH places they couple - the field source in getSource_*
!> and the energy equation in dgamdz_f.  The period average of the source
!> p_c exp(+i psi) projects to the same q_c, so one array per component serves
!> both, which is what makes the averaged system conserve beam plus field
!> energy exactly.
!>
!> In the helicity basis the same couplings are q_- = -alpha (u- J0 - u+ J1)
!> and q_+ = -alpha (u+ J0 - u- J1), u-+ = (cy +- cx)/2: J0 and J1 swap
!> partners between the two, so the helicities are driven in a ratio that is
!> u+/u- only for helical (u+ = 0) or linear (|u+| = |u-|) undulators.  Those
!> were the two polarisations a single envelope could carry.  For them this
!> reduces exactly to the single-envelope coupling, alpha sqrt(fp) JJ with
!> JJ = J0 - (u+/u-) J1: planar is bit-identical, helical has B_x = Atilde/sqrt(2)
!> and B_y = i B_x.  The derivation is in doc/manual.tex.
!>
!> xi is evaluated per macroparticle.  Measured against the carrier it goes as
!> 1/Gamma_j^2, but the jitter is in z2, so radiation at frequency f of the
!> carrier sees it as a phase jitter f times that, and couples through
!> J(f xi).  One envelope holds every frequency in its band, so there is no
!> single f; each macroparticle takes the one it is resonant with, f = 1/p2_j,
!> which is the content it exchanges energy with on the slow scale - hence the
!> 1/p2_j above.  p2_j goes as 1/Gamma_j^2 too, so xi_j barely depends on the
!> electron's energy: up to O(eta) and O(1/gamma^2) it is the textbook
!> aw^2 alpha^2 (cy^2 - cx^2)/4 / (1 + aw^2 alpha^2 fp), K^2/(4 + 2 K^2) for
!> planar, and what varies it from particle to particle is the module's alpha
!> and taper, not the energy spread.
!>
!> That is what a lattice module detuned through alpha needs: its electrons sit
!> at p2 = 1/f and amplify radiation at f, and xi measured against the carrier
!> instead under-couples a planar module at f = 0.75 by 6%, leaving it a
!> quarter short of the unaveraged power at any mesh.  The cost is content off
!> an electron's own resonance.  Carrier content seen by an electron at
!> Gamma_j gets J(xi/p2_j) where J(xi) would be exact, an error of about
!> 2 |Gamma_j - 1| xi |J'| (~0.2 (Gamma_j - 1) in the planar coupling, which
!> taking xi against the carrier per particle used to remove).  That coupling
!> is off resonance and so weak, and for a beam resonant with the carrier both
!> choices agree to O(rho).
!>
!> Odd harmonics.  The same figure-of-eight couples the beam to the odd
!> harmonics of the resonant frequency, and averaged mode can carry them as
!> further bands on the component axis (avgHarmonics in the input file).
!> Band h, h odd, holds
!>
!>     A_c^(h) = sqrt(2) Re[ B_c^(h) exp(-i h z2/2rho) ],
!>
!> and its drive is the period average of sqrt(2) w p_c exp(+i h z2/2rho).
!> With z2/2rho = theta_w - thetabar + xi sin(2 theta_w), xi measured against
!> the carrier, Jacobi-Anger gives
!> exp(i h xi sin(2 theta_w)) = sum_n J_n(h xi) exp(2 i n theta_w), and the
!> exp(+-i theta_w) of the quiver leaves a slow term only for n = -(h+-1)/2.
!> With m = (h-1)/2 and J_(-n) = (-1)^n J_n,
!>
!>     q_x^(h) = -(alpha cy / sqrt(2)) (-1)^m [J_m(h xi) - J_(m+1)(h xi)] exp(-i h thetabar),
!>     q_y^(h) = -i (alpha cx / sqrt(2)) (-1)^m [J_m(h xi) + J_(m+1)(h xi)] exp(-i h thetabar),
!>
!> which are q_x, q_y above at h = 1.  As for the fundamental, each
!> macroparticle takes xi at its own resonance: it radiates band h at h/p2_j
!> of the carrier, where the jitter is h xi_j with xi_j as above, 1/p2_j and
!> all.  Even h has no slow term on axis, because the quiver's
!> exp(+-i theta_w) needs h +- 1 even; in 3D the off-axis even-harmonic
!> coupling is carried to first order in slow transverse momentum and
!> transverse field slope via avgEvenCoupling / getResonantMomentumEven.  A
!> helical undulator has xi = 0 and J_m(0) = 0 for m >= 1, so no on-axis
!> harmonic coupling at all (its 2nd harmonic still couples off axis in 3D).
!> Products of two bands at different carriers average to zero, so each band
!> couples on its own: one q^(h) per component serves the band's source and
!> its share of dGamma/dz, energy is conserved summed over every component,
!> and |A_perp|^2 averages to the sum of |B|^2 over all of them.  Each band
!> kz2 less f/2rho, f = band%freq (getAvgCarrierKz2).  Here f = h, the case
!> derived above; the drive phase below is still h theta.
!>
!> The mesh is shared, so every band has the same envelope band in absolute
!> frequency, h +- 1/(2 lambdarPerCell) in units of the resonant frequency.
!> A detuning that moves the fundamental by d moves harmonic h by h d, so the
!> harmonics leave the band first: an energy spread or offset e is in band for
!> harmonic h while 2 h |e| < 1/(2 lambdarPerCell).
!>
!> Against the unaveraged solver on the 1D seeded planar deck the 3rd harmonic
!> agrees to 0.6%, and the 5th is 17% low, for reasons only partly understood;
!> see W3c in AVERAGED_MODE_ROADMAP.md.

module averaging

use puffin_kinds, only: WP, IP
use puffin_constants, only: pi
use GlobalTypes, only: tAvgBand, tUndulator, tFELFrame
use wigglerVar, only: getAlpha

implicit none (type, external)
private

public :: tAvgCoupling, getAvgUndAmps, getAvgPolarisation, &
          getAvgEnvelope, getAvgCoupling, avgJJ, avgJJh, getResonantMomentum, &
          avgEvenCoupling, getResonantMomentumEven, &
          getAvgBufferPqSq, getAvgAlpha, getAvgResonanceShift, getAvgBands, &
          tAvgFocusing, getAvgFocusCoef, getAvgFocusing, getAvgCarrierKz2


!> The period-averaged coupling at one zbar, common to every macroparticle.
!> The per-particle part (the Bessel factors and the phase) is added by
!> getResonantMomentum (odd harmonics) and getResonantMomentumEven (even
!> harmonics in 3D).

type :: tAvgCoupling
  real(kind=wp) :: ampX     ! alpha cy / sqrt(2) - |q_x| before its Bessel factor
  real(kind=wp) :: ampY     ! alpha cx / sqrt(2) - |q_y| before its Bessel factor
  real(kind=wp) :: xiCoef   ! xi_j = xiCoef (1 + eta p2_j)^3 / (Gamma_j^2 p2_j)
  real(kind=wp) :: wCoefX   ! wx_j = wCoefX (1 + eta p2_j)^3 / (Gamma_j^2 p2_j) * px_s
  real(kind=wp) :: wCoefY   ! wy_j = wCoefY (1 + eta p2_j)^3 / (Gamma_j^2 p2_j) * py_s
  real(kind=wp) :: rCoefX   ! rx_j = rCoefX (1 + eta p2_j) / Gamma_j (x wiggle amplitude)
  real(kind=wp) :: rCoefY   ! ry_j = rCoefY (1 + eta p2_j) / Gamma_j (y wiggle amplitude)
  real(kind=wp) :: pqSq     ! period average of |pperp_w|^2 = alpha^2 fp, for getP2Avg
  real(kind=wp) :: jjRef    ! J0 - J1 (the x factor) for the reference particle, for diagnostics
end type tAvgCoupling


!> The period-averaged transverse focusing at one zbar, common to every
!> macroparticle.  The per-particle (1 + eta p2)/Gamma is applied by
!> getAvgFocusing.  Zero in 1D, where there is no transverse dynamics.

type :: tAvgFocusing
  real(kind=wp) :: cNatX, cNatY   ! natural focusing, scaled by (1 + eta p2)/Gamma
  real(kind=wp) :: cSFX, cSFY     ! strong-focusing channel, energy-independent
end type tAvgFocusing


contains

!> On-axis amplitudes (cx, cy) of the undulator field in the main section,
!> bx = cx cos(zbar/2rho), by = cy sin(zbar/2rho).  Mirrors the iUndMain_G
!> branches of getBXfield/getBYfield at x = y = 0.  Takes the type and the
!> polarisation scalars rather than a tUndulator so the seed setup, which runs
!> before the lattice is built, can use it too.

  subroutine getAvgUndAmps(undType, fx, fy, cx, cy)

    character(*), intent(in) :: undType
    real(kind=wp), intent(in) :: fx, fy
    real(kind=wp), intent(out) :: cx, cy

    select case (trim(undType))

    case ("curved", "planepole")

      cx = 0.0_wp
      cy = 1.0_wp

    case ("helical")

      cx = 1.0_wp
      cy = 1.0_wp

    case default

!     'puffin' elliptical undulator - variable polarisation

      cx = fx
      cy = fy

    end select

  end subroutine getAvgUndAmps


!> Helicity weights of the quiver and the polarisation factor
!> fp = (cx^2 + cy^2)/2 = u-^2 + u+^2, the period average of |pperp_w|^2 / alpha^2.

  subroutine getAvgPolarisation(cx, cy, uMinus, uPlus, fp)

    real(kind=wp), intent(in) :: cx, cy
    real(kind=wp), intent(out) :: uMinus, uPlus, fp

    uMinus = 0.5_wp * (cy + cx)
    uPlus = 0.5_wp * (cy - cx)
    fp = 0.5_wp * (cx**2 + cy**2)

  end subroutine getAvgPolarisation


!> Period-averaged envelope of the undulator field, 0 to 1.  In the main
!> section it is 1; over the end ramps it follows the linear ramp of the by
!> field in bfields.f90, which rises over 2 periods (8 pi rho).  The unaveraged
!> helical/elliptical bx ramp instead rises over 1 period (pi rho to 5 pi rho,
!> mirroring 3 pi rho to 7 pi rho at exit) with 0.75 periods of full field per
!> end; averaged mode uses the 2-period by ramp for both components, so the
!> unaveraged bx end carries slightly more integrated field strength per end.

  real(kind=wp) function getAvgEnvelope(sZ, und, frame)

    real(kind=wp), intent(in) :: sZ
    type(tUndulator), intent(in) :: und
    type(tFELFrame), intent(in) :: frame

    real(kind=wp) :: rampLen

    getAvgEnvelope = 1.0_wp

    if (.not. und%model_undulator_ends) return

    rampLen = 8.0_wp * pi * frame%rho

    if (sZ <= und%z_start_undulator) then
      getAvgEnvelope = sZ / rampLen
    else if (sZ >= und%z_end_undulator) then
      getAvgEnvelope = 1.0_wp - (sZ - und%z_end_undulator) / rampLen
    end if

    getAvgEnvelope = min(max(getAvgEnvelope, 0.0_wp), 1.0_wp)

  end function getAvgEnvelope


!> The effective alpha at zbar = sZ: the taper (via getAlpha, on a local copy
!> so nothing is mutated) times the end-ramp envelope.  This is the alpha that
!> multiplies the undulator field everywhere in the averaged equations.

  real(kind=wp) function getAvgAlpha(sZ, und, frame)

    real(kind=wp), intent(in) :: sZ
    type(tUndulator), intent(in) :: und
    type(tFELFrame), intent(in) :: frame

    type(tUndulator) :: undLocal

    undLocal = und
    call getAlpha(sZ, undLocal)

    getAvgAlpha = undLocal%n2col * getAvgEnvelope(sZ, und, frame)

  end function getAvgAlpha


!> The period-averaged coupling at zbar = sZ.  alpha includes the taper (via
!> getAlpha, on a local copy so nothing is mutated) and the end-ramp envelope.

  subroutine getAvgCoupling(sZ, und, frame, cpl)

    real(kind=wp), intent(in) :: sZ
    type(tUndulator), intent(in) :: und
    type(tFELFrame), intent(in) :: frame
    type(tAvgCoupling), intent(out) :: cpl

    real(kind=wp) :: cx, cy, uMinus, uPlus, fp, alphaEff, p2Ref, jjY

    alphaEff = getAvgAlpha(sZ, und, frame)

    call getAvgUndAmps(und%undulator_type, und%fx, und%fy, cx, cy)
    call getAvgPolarisation(cx, cy, uMinus, uPlus, fp)

    cpl%ampX = alphaEff * cy * sqrt(0.5_wp)
    cpl%ampY = alphaEff * cx * sqrt(0.5_wp)
    cpl%pqSq = alphaEff**2 * fp

    cpl%xiCoef = frame%aw**2 * alphaEff**2 * 0.5_wp * (cy**2 - cx**2) &
                 / (4.0_wp * frame%eta * frame%gamma_ref**2)

    cpl%wCoefX = alphaEff * cy * frame%aw**2 / (frame%eta * frame%gamma_ref**2)
    cpl%wCoefY = alphaEff * cx * frame%aw**2 / (frame%eta * frame%gamma_ref**2)
    cpl%rCoefX = alphaEff * cy * 4.0_wp * frame%rho**2 * frame%kappa / sqrt(frame%eta)
    cpl%rCoefY = alphaEff * cx * 4.0_wp * frame%rho**2 * frame%kappa / sqrt(frame%eta)

!   Reference particle: Gamma = 1, no slow transverse momentum

    p2Ref = 1.0_wp / (1.0_wp + getAvgResonanceShift(alphaEff, fp, frame))

    call avgJJ(cpl, p2Ref, frame%eta, 1.0_wp, cpl%jjRef, jjY)

  end subroutine getAvgCoupling


!> The Bessel factors of the two Cartesian couplings for a macroparticle with
!> the given p2 and Gamma: jjX = J0(xi) - J1(xi), jjY = J0(xi) + J1(xi), with xi
!> taken at the frequency the particle is resonant with, 1/p2 of the carrier.
!> xi is signed, so a linear undulator along either axis gets J0(|xi|) - J1(|xi|)
!> on the component it drives.

  elemental subroutine avgJJ(cpl, p2, eta, gam, jjX, jjY)

    type(tAvgCoupling), intent(in) :: cpl
    real(kind=wp), intent(in) :: p2, eta, gam
    real(kind=wp), intent(out) :: jjX, jjY

    real(kind=wp) :: xi, j0, j1

    xi = cpl%xiCoef * (1.0_wp + eta * p2)**3 / (gam**2 * p2)

    j0 = bessel_j0(xi)
    j1 = bessel_j1(xi)

    jjX = j0 - j1
    jjY = j0 + j1

  end subroutine avgJJ


!> The Bessel factors of harmonic h's couplings, h odd and m = (h-1)/2:
!> jjX = (-1)^m [J_m(h xi) - J_(m+1)(h xi)], jjY = (-1)^m [J_m(h xi) + J_(m+1)(h xi)],
!> with xi at the particle's own resonance as in avgJJ, which these are at
!> h = 1.  The fundamental band keeps avgJJ, whose bessel_j0/bessel_j1 need not
!> agree with bessel_jn to the last bit, so that path is unchanged by the
!> harmonics.

  elemental subroutine avgJJh(cpl, h, p2, eta, gam, jjX, jjY)

    type(tAvgCoupling), intent(in) :: cpl
    integer(kind=ip), intent(in) :: h
    real(kind=wp), intent(in) :: p2, eta, gam
    real(kind=wp), intent(out) :: jjX, jjY

    real(kind=wp) :: hxi, jm, jm1
    integer :: m

    hxi = real(h, kind=wp) * cpl%xiCoef * (1.0_wp + eta * p2)**3 / (gam**2 * p2)
    m = int((h - 1_ip) / 2_ip)

    jm = bessel_jn(m, hxi)
    jm1 = bessel_jn(m + 1, hxi)

    jjX = jm - jm1
    jjY = jm + jm1

    if (mod(m, 2) == 1) then
      jjX = -jjX
      jjY = -jjY
    end if

  end subroutine avgJJh


!> The resonant momenta q_x, q_y of every macroparticle, theta_j = (zbar - z2_j)/2rho,
!>
!>     q_x = -ampX jjX exp(-i theta),     q_y = -i ampY jjY exp(-i theta),
!>
!> split into real (column 1 = x, 2 = y) and imaginary parts.  Each column
!> stands in for spr, spi wherever the electrons couple to that field
!> component.  sp2 must already hold the averaged p2 (getP2Avg).  Called from
!> inside the !$OMP PARALLEL region in getrhs, so it is an orphaned !$OMP DO
!> over private scalars, as getP2 is.  A helical undulator has xi = 0, both
!> Bessel factors 1, and skips the Bessel functions.
!>
!> With band (the field's band), odd bands b >= 2 fill columns 2b-1 and 2b the
!> same way for their harmonic h, with theta -> h theta and avgJJh's Bessel
!> factors.  Even bands are skipped (leaving their columns in sprRes/spiRes
!> untouched; they are handled in 3D by getResonantMomentumEven).  Without
!> band, or with the fundamental alone, only columns 1 and 2 are touched.

  subroutine getResonantMomentum(sZ, sz2, sgam, sp2, eta, rho, cpl, sprRes, spiRes, band)

    real(kind=wp), intent(in) :: sZ, eta, rho
    real(kind=wp), contiguous, intent(in) :: sz2(:), sgam(:), sp2(:)
    type(tAvgCoupling), intent(in) :: cpl
    real(kind=wp), contiguous, intent(out) :: sprRes(:,:), spiRes(:,:)
    type(tAvgBand), intent(in), optional :: band(:)

    integer :: i, ib, nBand
    real(kind=wp) :: inv2rho, theta, cth, sth, jjX, jjY, magX, magY, hth

    inv2rho = 1.0_wp / (2.0_wp * rho)

    if (cpl%xiCoef == 0.0_wp) then

!$OMP DO PRIVATE(theta, cth, sth)
      do i = 1, size(sz2)
        theta = (sZ - sz2(i)) * inv2rho
        cth = cos(theta)
        sth = sin(theta)
        sprRes(i,1) = -cpl%ampX * cth
        spiRes(i,1) = cpl%ampX * sth
        sprRes(i,2) = -cpl%ampY * sth
        spiRes(i,2) = -cpl%ampY * cth
      end do
!$OMP END DO

    else

!$OMP DO PRIVATE(theta, cth, sth, jjX, jjY, magX, magY)
      do i = 1, size(sz2)
        theta = (sZ - sz2(i)) * inv2rho
        cth = cos(theta)
        sth = sin(theta)
        call avgJJ(cpl, sp2(i), eta, sgam(i), jjX, jjY)
        magX = cpl%ampX * jjX
        magY = cpl%ampY * jjY
        sprRes(i,1) = -magX * cth
        spiRes(i,1) = magX * sth
        sprRes(i,2) = -magY * sth
        spiRes(i,2) = -magY * cth
      end do
!$OMP END DO

    end if

    nBand = 1
    if (present(band)) nBand = size(band)

    if (nBand > 1) then

!$OMP DO PRIVATE(ib, theta, hth, cth, sth, jjX, jjY, magX, magY)
      do i = 1, size(sz2)
        theta = (sZ - sz2(i)) * inv2rho
        do ib = 2, nBand
          if (mod(band(ib)%harm, 2_ip) == 0_ip) cycle
!         The drive phase is harm * theta, the band's carrier only while
!         freq = harm, as getAvgBands sets it.  A band off its harmonic needs
!         its phase built from freq (UKFELs/Puffin#155, step A3).
          hth = real(band(ib)%harm, kind=wp) * theta
          cth = cos(hth)
          sth = sin(hth)
          call avgJJh(cpl, band(ib)%harm, sp2(i), eta, sgam(i), jjX, jjY)
          magX = cpl%ampX * jjX
          magY = cpl%ampY * jjY
          sprRes(i,2*ib-1) = -magX * cth
          spiRes(i,2*ib-1) = magX * sth
          sprRes(i,2*ib) = -magY * sth
          spiRes(i,2*ib) = -magY * cth
        end do
      end do
!$OMP END DO

    end if

  end subroutine getResonantMomentum


!> First-order off-axis coupling coefficients (q0, q1x, q1y) for an even
!> harmonic h = 2n in 3D, general undulator polarisation (UKFELs/Puffin#155
!> part B).
!>
!> On axis the two halves of the quiver cancel at even h.  Off axis, two
!> first-order effects break the cancellation:
!>   1. Slow transverse momentum (pxs = spr, pys = -spi) couples directly to
!>      the field and adds a once-per-period wobble to z2 (both enter q0).
!>   2. Transverse field gradients (dB/dx, dB/dy) sampled along the quiver
!>      excursion x_w = -rx sin(theta_w), y_w = +ry cos(theta_w) enter q1x, q1y.
!>
!> The period-averaged interaction is
!>   <p_c A_c^(h)> = Re[ q0_c conj(B_c) + q1x_c conj(dB_c/dx) + q1y_c conj(dB_c/dy) ]
!> for each Cartesian component c in {x, y}, evaluated here BEFORE the slow
!> carrier phase exp(-i h theta) is applied (getResonantMomentumEven rotates
!> each coefficient by exp(-i h theta)).
!>
!> With n = h/2, z = h xi_j (at the electron's own resonance 1/p2_j), sgn = (-1)^n:
!>   C0    = sgn * J_n(z)
!>   Cp    = -0.5 * sgn * (J_{n-1}(z) + J_{n+1}(z))
!>   Sp_im =  0.5 * sgn * (J_{n+1}(z) - J_{n-1}(z))    (S_+ = i * Sp_im)
!> and the pre-phase coefficients are:
!>   q0_x  = sqrt(2)*pxs*C0 - ampX*h*wx*Sp_im - i*ampX*h*wy*(C0 + Cp)
!>   q1x_x =  i*ampX*rx*Sp_im
!>   q1y_x = -ampX*ry*(C0 + Cp)
!>   q0_y  = sqrt(2)*pys*C0 + ampY*h*wy*Sp_im + i*ampY*h*wx*(C0 - Cp)
!>   q1x_y =  ampY*rx*(C0 - Cp)
!>   q1y_y = -i*ampY*ry*Sp_im
!> where ampX = alpha cy / sqrt(2), ampY = alpha cx / sqrt(2).

  elemental subroutine avgEvenCoupling(cpl, h, pxs, pys, p2, eta, gam, &
                                       q0xr, q0xi, q1xxr, q1xxi, q1yxr, q1yxi, &
                                       q0yr, q0yi, q1xyr, q1xyi, q1yyr, q1yyi)

    type(tAvgCoupling), intent(in) :: cpl
    integer(kind=ip), intent(in) :: h
    real(kind=wp), intent(in) :: pxs, pys, p2, eta, gam
    real(kind=wp), intent(out) :: q0xr, q0xi, q1xxr, q1xxi, q1yxr, q1yxi
    real(kind=wp), intent(out) :: q0yr, q0yi, q1xyr, q1xyi, q1yyr, q1yyi

    real(kind=wp), parameter :: sqrt2 = sqrt(2.0_wp)
    real(kind=wp) :: ep2, fac3, fac1, hreal, z, jn, jnm1, jnp1, sgn
    real(kind=wp) :: c0, cp, spIm, hwx, hwy, rx, ry
    integer :: n

    n = int(h / 2_ip)
    hreal = real(h, kind=wp)

    ep2 = 1.0_wp + eta * p2
    fac1 = ep2 / gam
    fac3 = ep2**3 / (gam**2 * p2)

    z = hreal * cpl%xiCoef * fac3
    jn = bessel_jn(n, z)
    jnm1 = bessel_jn(n - 1, z)
    jnp1 = bessel_jn(n + 1, z)

    if (mod(n, 2) == 1) then
      sgn = -1.0_wp
    else
      sgn = 1.0_wp
    end if

    c0 = sgn * jn
    cp = -0.5_wp * sgn * (jnm1 + jnp1)
    spIm = 0.5_wp * sgn * (jnp1 - jnm1)

    hwx = hreal * cpl%wCoefX * fac3 * pxs
    hwy = hreal * cpl%wCoefY * fac3 * pys
    rx = cpl%rCoefX * fac1
    ry = cpl%rCoefY * fac1

!   Component x (pre-phase)

    q0xr  = sqrt2 * pxs * c0 - cpl%ampX * hwx * spIm
    q0xi  = -cpl%ampX * hwy * (c0 + cp)
    q1xxr = 0.0_wp
    q1xxi = cpl%ampX * rx * spIm
    q1yxr = -cpl%ampX * ry * (c0 + cp)
    q1yxi = 0.0_wp

!   Component y (pre-phase)

    q0yr  = sqrt2 * pys * c0 + cpl%ampY * hwy * spIm
    q0yi  = cpl%ampY * hwx * (c0 - cp)
    q1xyr = cpl%ampY * rx * (c0 - cp)
    q1xyi = 0.0_wp
    q1yyr = 0.0_wp
    q1yyi = -cpl%ampY * ry * spIm

  end subroutine avgEvenCoupling


!> Per-macroparticle off-axis coupling arrays (q0, q1x, q1y) for one even
!> harmonic h, rotated by the slow phase exp(-i h theta_j).  Column 1 is the
!> x field component, column 2 is y.  Takes spr = px_s and spi = -py_s.
!> Orphaned !$OMP DO, called from inside the !$OMP PARALLEL region in getrhs.

  subroutine getResonantMomentumEven(sZ, sz2, spr, spi, sgam, sp2, eta, rho, cpl, h, &
                                     q0r, q0i, q1xr, q1xi, q1yr, q1yi)

    real(kind=wp), intent(in) :: sZ, eta, rho
    real(kind=wp), contiguous, intent(in) :: sz2(:), spr(:), spi(:), sgam(:), sp2(:)
    type(tAvgCoupling), intent(in) :: cpl
    integer(kind=ip), intent(in) :: h
    real(kind=wp), contiguous, intent(out) :: q0r(:,:), q0i(:,:), &
                                              q1xr(:,:), q1xi(:,:), &
                                              q1yr(:,:), q1yi(:,:)

    integer :: i
    real(kind=wp) :: inv2rho, hreal, hth, cth, sth
    real(kind=wp) :: b0xr, b0xi, b1xxr, b1xxi, b1yxr, b1yxi
    real(kind=wp) :: b0yr, b0yi, b1xyr, b1xyi, b1yyr, b1yyi

    inv2rho = 1.0_wp / (2.0_wp * rho)
    hreal = real(h, kind=wp)

!$OMP DO PRIVATE(hth, cth, sth, b0xr, b0xi, b1xxr, b1xxi, b1yxr, b1yxi, &
!$OMP            b0yr, b0yi, b1xyr, b1xyi, b1yyr, b1yyi)
    do i = 1, size(sz2)

      hth = hreal * (sZ - sz2(i)) * inv2rho
      cth = cos(hth)
      sth = sin(hth)

      call avgEvenCoupling(cpl, h, spr(i), -spi(i), sp2(i), eta, sgam(i), &
                           b0xr, b0xi, b1xxr, b1xxi, b1yxr, b1yxi, &
                           b0yr, b0yi, b1xyr, b1xyi, b1yyr, b1yyi)

!     Multiply each pre-phase complex coefficient (a + i b) by exp(-i hth)
!     = cos(hth) - i sin(hth): Re = a*cth + b*sth, Im = b*cth - a*sth.

      q0r(i,1)  = b0xr * cth + b0xi * sth
      q0i(i,1)  = b0xi * cth - b0xr * sth
      q1xr(i,1) = b1xxr * cth + b1xxi * sth
      q1xi(i,1) = b1xxi * cth - b1xxr * sth
      q1yr(i,1) = b1yxr * cth + b1yxi * sth
      q1yi(i,1) = b1yxi * cth - b1yxr * sth

      q0r(i,2)  = b0yr * cth + b0yi * sth
      q0i(i,2)  = b0yi * cth - b0yr * sth
      q1xr(i,2) = b1xyr * cth + b1xyi * sth
      q1xi(i,2) = b1xyi * cth - b1xyr * sth
      q1yr(i,2) = b1yyr * cth + b1yyi * sth
      q1yi(i,2) = b1yyi * cth - b1yyr * sth

    end do
!$OMP END DO

  end subroutine getResonantMomentumEven


!> Period-averaged transverse focusing coefficients at zbar = sZ.
!>
!> In 1D bz = 0 and the slow transverse momentum is constant, so averaged mode
!> leaves dpperp/dz at zero.  In 3D the natural focusing has to be put back by
!> hand, because it lives entirely in products of two fast quantities, which is
!> exactly what averaging removes:
!>
!>   1. The bz beat.  bz oscillates at theta_w and, to first order off axis,
!>      bz = sqrt(eta)/(2rho) (-cx x sin theta_w + cy y cos theta_w) for every
!>      undulator type here.  The -i kappa (1+eta p2)/Gamma alpha bz p term in
!>      dpperp/dz has <bz p_slow> = 0, but beating bz against the quiver
!>      pperp_w = -alpha [u+ exp(i theta_w) + u- exp(-i theta_w)] leaves
!>
!>          <bz pperp_w> = -alpha sqrt(eta)/(4rho) (cy^2 y + i cx^2 x),
!>
!>      using u- + u+ = cy and u- - u+ = cx.
!>
!>   2. The off-axis structure of bx, by seen along the quiver excursion.  Only
!>      the curved-pole undulator has any: by = cosh(kx x) cosh(ky y) sin theta_w
!>      and bx = (kx/ky) sinh(kx x) sinh(ky y) sin theta_w.  Neither has a term
!>      linear in x or y, so their own period average vanishes; what survives is
!>      the field sampled along the quiver excursion, x_w = -2 rho C alpha cy
!>      sin theta_w with C = 2 rho kappa (1 + eta p2) / (sqrt(eta) Gamma), the
!>      coefficient in dx/dz.  That gives <d(by)/dx x_w> = -rho C alpha cy^2 kx^2 x
!>      and <bx> = -rho C alpha cy kx^2 y: focusing in x, defocusing in y, which
!>      is what canting the poles is for.  kx_undulator is zero for every other
!>      undulator type, so the term switches itself off.
!>
!> Writing the result as d2x/dz2 = -kbx^2 x, d2y/dz2 = -kby^2 y reproduces the
!> sKBetaX_G / sKBetaY_G that calcScaling sets for the reference particle -
!> kappa/sqrt(2) for helical in both planes, 0 and kappa/sqrt(2) for planepole,
!> kappa/2 and kappa/2 for curved - and testAveraging.pf checks all three.
!>
!> The non-physical strong-focusing channel (qFocussing) is already slow: it
!> adds static terms to bx and by, and survives averaging as it stands, with
!> one factor of alpha as in dppdz_r_f/dppdz_i_f.
!>
!> Dropped, as in the unaveraged-to-averaged step generally, is the radiation
!> term eta p2 A / kappa^2: it rotates against the carrier and averages away.

  subroutine getAvgFocusCoef(sZ, und, frame, qFocusing, foc)

    real(kind=wp), intent(in) :: sZ
    type(tUndulator), intent(in) :: und
    type(tFELFrame), intent(in) :: frame
    logical, intent(in) :: qFocusing
    type(tAvgFocusing), intent(out) :: foc

    real(kind=wp) :: cx, cy, alphaEff, sqrtEta, kxuSq

    alphaEff = getAvgAlpha(sZ, und, frame)

    call getAvgUndAmps(und%undulator_type, und%fx, und%fy, cx, cy)

    sqrtEta = sqrt(frame%eta)

!   Only the curved-pole undulator has off-axis structure in bx, by.  Keyed on
!   the type rather than on kx_undulator, which calcScaling leaves untouched
!   for the helical and elliptical types.  kx_undulator and ky_undulator are
!   always set equal ("giving equal focusing for now"), which is what lets the
!   bz beat keep its on-axis form here.

    kxuSq = 0.0_wp
    if (trim(und%undulator_type) == "curved") kxuSq = und%kx_undulator**2

!   The two parts come from different places, which is why only the first
!   transposes between the planes.
!
!   The 1/4rho terms are each plane's own quiver beating against the on-axis
!   gradient of bz.  With pperp_w = (-cy cos psi, -cx sin psi) and
!   bz = sqrt(eta)/2rho (-fx x sin psi + fy y cos psi), the x force picks up
!   <sin^2> = 1/2 off cx fx and the y force <cos^2> = 1/2 off cy fy, giving
!   cx^2 in x and cy^2 in y.  Genuinely symmetric under x <-> y.
!
!   The kxuSq terms come from the curvature of the pole faces, which is
!   geometry and not a polarisation amplitude, so there is no cx or cy in them
!   to transpose - and a curved pole is not an x <-> y symmetric configuration
!   anyway: the electron wiggles in x alone and both planes are focused by that
!   one quiver, hence the sign difference rather than a swap.  They used to
!   carry cy^2 and cy respectively, which was decoration: kxuSq is nonzero only
!   for "curved", where getAvgUndAmps gives cx = 0, cy = 1 and the field
!   expressions in bfields.f90 contain no fx or fy at all, so cy^2, cy and 1
!   could not be told apart.  Should kx_undulator ever reach another type, or
!   calcScaling stop setting kx == ky, this term needs deriving from the period
!   average of dppdz_r_f/dppdz_i_f rather than trusting either form - see the
!   focusing note in the W3b section of AVERAGED_MODE_ROADMAP.md.

    foc%cNatX = frame%kappa * alphaEff**2 * &
                ( sqrtEta * cx**2 / (4.0_wp * frame%rho) &
                  + frame%rho * kxuSq / sqrtEta )

    foc%cNatY = frame%kappa * alphaEff**2 * &
                ( sqrtEta * cy**2 / (4.0_wp * frame%rho) &
                  - frame%rho * kxuSq / sqrtEta )

    foc%cSFX = 0.0_wp
    foc%cSFY = 0.0_wp

    if (qFocusing) then

      foc%cSFX = alphaEff * sqrtEta * und%k_beta_x_sf**2 / &
                 (2.0_wp * frame%rho * frame%kappa)
      foc%cSFY = alphaEff * sqrtEta * und%k_beta_y_sf**2 / &
                 (2.0_wp * frame%rho * frame%kappa)

    end if

  end subroutine getAvgFocusCoef


!> d/dz of the slow transverse momentum in averaged mode, from getAvgFocusCoef.
!> sdpi carries the opposite sign because spi is -py and dy/dz goes as -spi, so
!> both planes come out focusing for positive coefficients.  sp2 must already
!> hold the averaged p2 (getP2Avg).  Called from inside the !$OMP PARALLEL
!> region in getrhs, so it is an orphaned !$OMP DO, as getResonantMomentum is.

  subroutine getAvgFocusing(sx, sy, sgam, sp2, eta, foc, sdpr, sdpi)

    real(kind=wp), contiguous, intent(in) :: sx(:), sy(:), sgam(:), sp2(:)
    real(kind=wp), intent(in) :: eta
    type(tAvgFocusing), intent(in) :: foc
    real(kind=wp), contiguous, intent(out) :: sdpr(:), sdpi(:)

    integer :: i
    real(kind=wp) :: gam_fac

!$OMP DO PRIVATE(gam_fac)
    do i = 1, size(sx)
      gam_fac = (1.0_wp + eta * sp2(i)) / sgam(i)
      sdpr(i) = -(foc%cNatX * gam_fac + foc%cSFX) * sx(i)
      sdpi(i) = (foc%cNatY * gam_fac + foc%cSFY) * sy(i)
    end do
!$OMP END DO

  end subroutine getAvgFocusing


!> Offset from the stored envelope's z2 wavenumber to the physical one, for
!> the band whose carrier is at freq, in units of the resonant frequency (1 for
!> the fundamental).  The field is A_c = sqrt(2) Re[B_c exp(-i freq z2 / 2rho)],
!> so an envelope Fourier mode at kz2 is physically at kz2 - freq/2rho.
!> Diffraction, and the absorbing boundary, are frequency dependent and must use
!> the physical wavenumber; the envelope's own kz2 = 0 mode is the carrier.  Not
!> applied outside averaged mode, where the mesh already resolves the carrier.

  real(kind=wp) function getAvgCarrierKz2(rho, freq)

    real(kind=wp), intent(in) :: rho, freq

    getAvgCarrierKz2 = -freq / (2.0_wp * rho)

  end function getAvgCarrierKz2


!> The averaged-mode field bands, from the avgHarmonics input: the fundamental
!> first, then the nonzero entries in ascending order, each with its carrier
!> exactly on its harmonic.
!> chkAveraged has already rejected anything outside distinct harmonics >= 2
!> (odd only in 1D; odd or even in 3D).

  subroutine getAvgBands(harmIn, band)

    integer(kind=ip), intent(in) :: harmIn(:)
    type(tAvgBand), allocatable, intent(out) :: band(:)

    integer(kind=ip), allocatable :: extra(:)
    integer(kind=ip) :: t
    integer :: i, j

    extra = pack(harmIn, harmIn /= 0_ip)

!   Insertion sort - there are at most a handful

    do i = 2, size(extra)
      t = extra(i)
      j = i - 1
      do while (j >= 1)
        if (extra(j) <= t) exit
        extra(j+1) = extra(j)
        j = j - 1
      end do
      extra(j+1) = t
    end do

    allocate(band(size(extra) + 1))
    band(1)%harm = 1_ip
    band(2:)%harm = extra
    band%freq = real(band%harm, kind=wp)

  end subroutine getAvgBands


!> Upper bound over the module on the period-averaged quiver |pperp|^2, for
!> sizing the parallel field buffers (calcBuff).  p2 grows with |pperp|^2, so
!> taking the larger end of the linear taper, and ignoring the end ramps that
!> only reduce it, over-estimates the slippage - which is the safe side.

  real(kind=wp) function getAvgBufferPqSq(und)

    type(tUndulator), intent(in) :: und

    real(kind=wp) :: cx, cy, uMinus, uPlus, fp, alpha0, alpha1

    call getAvgUndAmps(und%undulator_type, und%fx, und%fy, cx, cy)
    call getAvgPolarisation(cx, cy, uMinus, uPlus, fp)

    alpha0 = und%n2col_initial
    alpha1 = und%n2col_initial + und%undulator_gradient * &
                                 (und%z_end_undulator - und%z_start_undulator)

    getAvgBufferPqSq = fp * max(alpha0**2, alpha1**2)

  end function getAvgBufferPqSq


!> Resonant frequency, relative to the carrier, minus 1, of a reference
!> electron (Gamma = 1, no slow pperp) in an undulator of strength alpha and
!> polarisation factor fp.  Such an electron slips p2 resonant wavelengths per
!> period (getP2Avg with pqSq = alpha^2 fp), so it is resonant with 1/p2 of
!> the carrier frequency.  The carrier is the resonance of the main-input
!> undulator, which fixes frame%eta, so this is zero to rounding for alpha = 1
!> and that undulator's fp.  A lattice module detuned through alpha, or a
!> taper, moves it; the envelope mesh holds roughly +/- 1/(2 lambdarPerCell).
!> Returns huge() if the undulator is too strong for the electron to move
!> forward at all.

  pure real(kind=wp) function getAvgResonanceShift(alpha, fp, frame)

    real(kind=wp), intent(in) :: alpha, fp
    type(tFELFrame), intent(in) :: frame

    real(kind=wp) :: u, rt

    u = (1.0_wp + frame%aw**2 * alpha**2 * fp) / frame%gamma_ref**2

    if (u >= 1.0_wp) then
      getAvgResonanceShift = huge(1.0_wp)
      return
    end if

    rt = sqrt(1.0_wp - u)
    getAvgResonanceShift = frame%eta * rt * (1.0_wp + rt) / u - 1.0_wp

  end function getAvgResonanceShift


end module averaging
