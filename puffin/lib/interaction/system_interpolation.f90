! Copyright 2012-2018, University of Strathclyde
! Authors: Lawrence T. Campbell
! License: BSD-3-Clause

!> @author
!> Lawrence Campbell,
!> University of Strathclyde,
!> Glasgow, UK
!> @brief
!> Module containing routines dealing with the interpolation of the
!> macroparticles to the 3D field mesh.
!>
!> The trilinear interpolation of each macroparticle onto its 8 surrounding
!> field nodes is done in a single pass: locate the nodes, form the 8
!> weights, gather the field at the macroparticle and scatter its source term
!> back onto the same nodes. Doing the three in one loop keeps the weights in
!> registers, where they used to be written to an (8, nElectrons) array and
!> read back twice - at 400k macroparticles that was 25 MB streamed three
!> times per RHS evaluation, plus the allocation of it and of a node index
!> array on every call.


module FiElec

use puffin_kinds, only: WP, IPL, IP
use globals, only: NZ2_G, ntrndsi_G, nspinDX, nspinDY, fieldMesh, iTemporal, s_chi_bar_G, &
  procelectrons_G, nspinDR, iMaxAzimMode_G, iRadialCoreNodes_G, sRadialDr0_G, r_c_G, r_area_G
use RadialGrid, only: locateRadialCell
use GlobalTypes, only: tSimulationFlags, tFieldValues

implicit none (type, external)
private

public :: getinteract_3d, getinteract_3d_slope, getinteract_cyl, getinteract_cyl_kernel


contains


!> Interpolate the field to the macroparticles and their source term back to
!> the field mesh, for one field envelope.
!>
!> On return sFr/sFi hold the field at each macroparticle and sDADzr/sDADzi
!> have had the macroparticles' source term added to them. Both use the same
!> trilinear weights, and every floating point operation, and the order in
!> which contributions are added into each node and each macroparticle, is the
!> one the separate getInterps/getFFelecs/getSource passes used, so the result
!> is bit-for-bit unchanged.
!>
!> A macroparticle outside the inner transverse mesh, or past the end of the
!> local field, clears flags%inner_xy_ok / flags%parallel_arrays_ok as before
!> and is skipped: the caller discards the whole derivative and redistributes
!> when either flag is down, so the remaining macroparticles' contributions
!> are never used, and skipping keeps the out-of-range one from indexing
!> outside the arrays.

subroutine getInteract_3D(sx, sy, sz2, sAr, sAi, sDADzr, sDADzi, &
                          spr, spi, sgam, seta, flags, field)

use rhs_vars, only: halfx, halfy, dx, dy, dz2, dV3, sp2, sField4ElecReal, &
  sField4ElecImag

real(kind=wp), contiguous, intent(in) :: sx(:), sy(:), sz2(:)
real(kind=wp), contiguous, intent(in) :: sAr(:), sAi(:)
real(kind=wp), contiguous, intent(inout) :: sDADzr(:), sDADzi(:)
real(kind=wp), contiguous, intent(in) :: spr(:), spi(:), sgam(:)
real(kind=wp), intent(in) :: seta
type(tSimulationFlags), intent(inout) :: flags
type(tFieldValues), intent(in) :: field

  call getInteract_3D_kernel(sx, sy, sz2, sAr, sAi, sDADzr, sDADzi, &
                             sField4ElecReal, sField4ElecImag, &
                             spr, spi, sgam, seta, s_chi_bar_G, sp2, &
                             halfx, halfy, dx, dy, dz2, dV3, &
                             nspinDX, nspinDY, ntrndsi_G, NZ2_G, &
                             field%fz2, field%bz2, (fieldMesh == iTemporal), &
                             procelectrons_G(1), flags)

end subroutine getInteract_3D



!> The loop of getInteract_3D. Module data comes in as dummy arguments so
!> that its base addresses are loop invariant by construction - otherwise
!> the !$OMP ATOMIC updates, which act as memory barriers, force the array
!> descriptors to be reloaded every iteration (see
!> benchmark/RESULTS-2026-08-07-globals-refactor.md).
!>
!> The scatter needs !$OMP ATOMIC only when several threads share the loop.
!> An atomic update compiles to a locked compare-and-swap whatever the team
!> size, and with 16 per macroparticle it used to dominate the 3D step even
!> on one thread, so a team of one takes plain updates instead. Both branches
!> add the same terms in the same order.

subroutine getInteract_3D_kernel(sx, sy, sz2, sAr, sAi, sDADzr, sDADzi, &
                                 sFr, sFi, spr, spi, sgam, seta, &
                                 s_chi_bar, sp2, halfx, halfy, dx, dy, dz2, dV3, &
                                 nspinDX, nspinDY, ntrndsi, nz2, fz2, bz2, &
                                 qTemporal, nLocalElecs, flags)

!$ use omp_lib, only: omp_get_num_threads

real(kind=wp), contiguous, intent(in) :: sx(:), sy(:), sz2(:)
real(kind=wp), contiguous, intent(in) :: sAr(:), sAi(:)
real(kind=wp), contiguous, intent(inout) :: sDADzr(:), sDADzi(:)
real(kind=wp), contiguous, intent(inout) :: sFr(:), sFi(:)
real(kind=wp), contiguous, intent(in) :: spr(:), spi(:), sgam(:)
real(kind=wp), intent(in) :: seta
real(kind=wp), contiguous, intent(in) :: s_chi_bar(:), sp2(:)
real(kind=wp), intent(in) :: halfx, halfy, dx, dy, dz2, dV3
integer(kind=ip), intent(in) :: nspinDX, nspinDY, ntrndsi, nz2, fz2, bz2
logical, intent(in) :: qTemporal
integer(kind=ipl), intent(in) :: nLocalElecs
type(tSimulationFlags), intent(inout) :: flags

integer(kind=ipl) :: i
integer(kind=ip) :: xnode, ynode, z2node, p, p2, p3, p4, p5, p6, p7, p8
real(kind=wp) :: locx, locy, locz2, x_in1, x_in2, y_in1, y_in2, z2_in1, z2_in2
real(kind=wp) :: w1, w2, w3, w4, w5, w6, w7, w8
real(kind=wp) :: fr, fi, dadzRInst, dadzIInst
logical :: qAtomic

  qAtomic = .false.
!$ qAtomic = (omp_get_num_threads() > 1)

!$OMP DO PRIVATE(xnode, ynode, z2node, p, p2, p3, p4, p5, p6, p7, p8, &
!$OMP locx, locy, locz2, x_in1, x_in2, y_in1, y_in2, z2_in1, z2_in2, &
!$OMP w1, w2, w3, w4, w5, w6, w7, w8, fr, fi, dadzRInst, dadzIInst)
  do i = 1, nLocalElecs

!                  Get surrounding nodes

    xnode = floor( (sx(i) + halfx ) / dx)  + 1_IP
    locx = sx(i) + halfx - real(xnode  - 1_IP, kind=wp) * dx
    x_in2 = locx / dx
    x_in1 = (1.0_wp - x_in2)

    ynode = floor( (sy(i) + halfy )  / dy)  + 1_IP
    locy = sy(i) + halfy - real(ynode  - 1_IP, kind=wp) * dy
    y_in2 = locy / dy
    y_in1 = (1.0_wp - y_in2)

    z2node = floor(sz2(i)  / dz2)  + 1_IP
    locz2 = sz2(i) - real(z2node  - 1_IP, kind=wp) * dz2
    z2_in2 = locz2 / dz2
    z2_in1 = (1.0_wp - z2_in2)

    if (qTemporal) then
      if (z2node >= nz2) then
        print*, "Z2 coord is too large!! with node:", z2node, &
                " and pos ", sz2(i)
        STOP
      end if
    end if

    if ((xnode >= nspinDX) .or. (xnode < 1) .or. &
        (ynode >= nspinDY) .or. (ynode < 1)) then
      flags%inner_xy_ok = .false.
      flags%parallel_arrays_ok = .false.
      cycle
    end if

    if (z2node >= bz2) then
      flags%parallel_arrays_ok = .false.
      cycle
    end if

!                  Weights for the interpolant

    w1 = x_in1 * y_in1 * z2_in1
    w2 = x_in2 * y_in1 * z2_in1
    w3 = x_in1 * y_in2 * z2_in1
    w4 = x_in2 * y_in2 * z2_in1
    w5 = x_in1 * y_in1 * z2_in2
    w6 = x_in2 * y_in1 * z2_in2
    w7 = x_in1 * y_in2 * z2_in2
    w8 = x_in2 * y_in2 * z2_in2

!                  Node indices. The primary node is found with int() rather
!                  than floor(), as it always has been - the two agree for
!                  every macroparticle that passes the checks above.

    p = (int( (sx(i)+halfx)  / dx, kind=ip)  + 1_IP) + &
        (int( (sy(i)+halfy)  / dy, kind=ip) * nspinDX )  + &
        (nspinDX * nspinDY * int(sz2(i)  / dz2, kind=ip) ) - &
        (fz2-1)*ntrndsi
    p2 = p + 1_ip
    p3 = p + nspinDX
    p4 = p + nspinDX + 1_ip
    p5 = p + ntrndsi
    p6 = p + ntrndsi + 1_ip
    p7 = p + ntrndsi + nspinDX
    p8 = p + ntrndsi + nspinDX + 1_ip

!                  Field at the macroparticle

    fr = 0.0_wp
    fr = w1 * sAr(p)  + fr
    fr = w2 * sAr(p2) + fr
    fr = w3 * sAr(p3) + fr
    fr = w4 * sAr(p4) + fr
    fr = w5 * sAr(p5) + fr
    fr = w6 * sAr(p6) + fr
    fr = w7 * sAr(p7) + fr
    fr = w8 * sAr(p8) + fr
    sFr(i) = fr

    fi = 0.0_wp
    fi = w1 * sAi(p)  + fi
    fi = w2 * sAi(p2) + fi
    fi = w3 * sAi(p3) + fi
    fi = w4 * sAi(p4) + fi
    fi = w5 * sAi(p5) + fi
    fi = w6 * sAi(p6) + fi
    fi = w7 * sAi(p7) + fi
    fi = w8 * sAi(p8) + fi
    sFi(i) = fi

!                  'Instantaneous' dA/dz from this macroparticle

    dadzRInst = ((s_chi_bar(i)/dV3) * (1 + seta * sp2(i) ) &
                      * spr(i) / sgam(i) )

    dadzIInst = ((s_chi_bar(i)/dV3) * (1 + seta * sp2(i) ) &
                      * spi(i) / sgam(i) )

    if (qAtomic) then

      !$OMP ATOMIC
      sDADzr(p)  = w1 * dadzRInst + sDADzr(p)
      !$OMP ATOMIC
      sDADzr(p2) = w2 * dadzRInst + sDADzr(p2)
      !$OMP ATOMIC
      sDADzr(p3) = w3 * dadzRInst + sDADzr(p3)
      !$OMP ATOMIC
      sDADzr(p4) = w4 * dadzRInst + sDADzr(p4)
      !$OMP ATOMIC
      sDADzr(p5) = w5 * dadzRInst + sDADzr(p5)
      !$OMP ATOMIC
      sDADzr(p6) = w6 * dadzRInst + sDADzr(p6)
      !$OMP ATOMIC
      sDADzr(p7) = w7 * dadzRInst + sDADzr(p7)
      !$OMP ATOMIC
      sDADzr(p8) = w8 * dadzRInst + sDADzr(p8)

      !$OMP ATOMIC
      sDADzi(p)  = w1 * dadzIInst + sDADzi(p)
      !$OMP ATOMIC
      sDADzi(p2) = w2 * dadzIInst + sDADzi(p2)
      !$OMP ATOMIC
      sDADzi(p3) = w3 * dadzIInst + sDADzi(p3)
      !$OMP ATOMIC
      sDADzi(p4) = w4 * dadzIInst + sDADzi(p4)
      !$OMP ATOMIC
      sDADzi(p5) = w5 * dadzIInst + sDADzi(p5)
      !$OMP ATOMIC
      sDADzi(p6) = w6 * dadzIInst + sDADzi(p6)
      !$OMP ATOMIC
      sDADzi(p7) = w7 * dadzIInst + sDADzi(p7)
      !$OMP ATOMIC
      sDADzi(p8) = w8 * dadzIInst + sDADzi(p8)

    else

      sDADzr(p)  = w1 * dadzRInst + sDADzr(p)
      sDADzr(p2) = w2 * dadzRInst + sDADzr(p2)
      sDADzr(p3) = w3 * dadzRInst + sDADzr(p3)
      sDADzr(p4) = w4 * dadzRInst + sDADzr(p4)
      sDADzr(p5) = w5 * dadzRInst + sDADzr(p5)
      sDADzr(p6) = w6 * dadzRInst + sDADzr(p6)
      sDADzr(p7) = w7 * dadzRInst + sDADzr(p7)
      sDADzr(p8) = w8 * dadzRInst + sDADzr(p8)

      sDADzi(p)  = w1 * dadzIInst + sDADzi(p)
      sDADzi(p2) = w2 * dadzIInst + sDADzi(p2)
      sDADzi(p3) = w3 * dadzIInst + sDADzi(p3)
      sDADzi(p4) = w4 * dadzIInst + sDADzi(p4)
      sDADzi(p5) = w5 * dadzIInst + sDADzi(p5)
      sDADzi(p6) = w6 * dadzIInst + sDADzi(p6)
      sDADzi(p7) = w7 * dadzIInst + sDADzi(p7)
      sDADzi(p8) = w8 * dadzIInst + sDADzi(p8)

    end if

  end do
!$OMP END DO

end subroutine getInteract_3D_kernel


!> 3D field gather and exact-transpose source scatter with transverse field
!> slopes (dB/dx, dB/dy), for even-harmonic bands in averaged mode
!> (UKFELs/Puffin#155 part B).
!>
!> For each macroparticle i:
!>   B_i      = sum_k w_k  B_{p_k}
!>   dB/dx_i  = sum_k wx_k B_{p_k}
!>   dB/dy_i  = sum_k wy_k B_{p_k}
!> where wx_k = d(w_k)/dx and wy_k = d(w_k)/dy are the derivatives of the
!> trilinear weights.  Returns the real energy-equation drive
!>   sDrive(i) = Re[ q0 conj(B) + q1x conj(dB/dx) + q1y conj(dB/dy) ]
!> and scatters the exact transpose
!>   sDADz_{p_k} += fac * (w_k q0 + wx_k q1x + wy_k q1y)
!> onto the 8 surrounding nodes, conserving beam plus field energy to roundoff.

subroutine getInteract_3D_slope(sx, sy, sz2, sAr, sAi, sDADzr, sDADzi, &
                                q0r, q0i, q1xr, q1xi, q1yr, q1yi, sDrive, &
                                sgam, seta, flags, field)

use rhs_vars, only: halfx, halfy, dx, dy, dz2, dV3, sp2

real(kind=wp), contiguous, intent(in) :: sx(:), sy(:), sz2(:)
real(kind=wp), contiguous, intent(in) :: sAr(:), sAi(:)
real(kind=wp), contiguous, intent(inout) :: sDADzr(:), sDADzi(:)
real(kind=wp), contiguous, intent(in) :: q0r(:), q0i(:), q1xr(:), q1xi(:), q1yr(:), q1yi(:)
real(kind=wp), contiguous, intent(out) :: sDrive(:)
real(kind=wp), contiguous, intent(in) :: sgam(:)
real(kind=wp), intent(in) :: seta
type(tSimulationFlags), intent(inout) :: flags
type(tFieldValues), intent(in) :: field

  call getInteract_3D_slope_kernel(sx, sy, sz2, sAr, sAi, sDADzr, sDADzi, &
                                   q0r, q0i, q1xr, q1xi, q1yr, q1yi, sDrive, &
                                   sgam, seta, s_chi_bar_G, sp2, &
                                   halfx, halfy, dx, dy, dz2, dV3, &
                                   nspinDX, nspinDY, ntrndsi_G, NZ2_G, &
                                   field%fz2, field%bz2, (fieldMesh == iTemporal), &
                                   procelectrons_G(1), flags)

end subroutine getInteract_3D_slope


subroutine getInteract_3D_slope_kernel(sx, sy, sz2, sAr, sAi, sDADzr, sDADzi, &
                                       q0r, q0i, q1xr, q1xi, q1yr, q1yi, sDrive, &
                                       sgam, seta, s_chi_bar, sp2, &
                                       halfx, halfy, dx, dy, dz2, dV3, &
                                       nspinDX, nspinDY, ntrndsi, nz2, fz2, bz2, &
                                       qTemporal, nLocalElecs, flags)

!$ use omp_lib, only: omp_get_num_threads

real(kind=wp), contiguous, intent(in) :: sx(:), sy(:), sz2(:)
real(kind=wp), contiguous, intent(in) :: sAr(:), sAi(:)
real(kind=wp), contiguous, intent(inout) :: sDADzr(:), sDADzi(:)
real(kind=wp), contiguous, intent(in) :: q0r(:), q0i(:), q1xr(:), q1xi(:), q1yr(:), q1yi(:)
real(kind=wp), contiguous, intent(out) :: sDrive(:)
real(kind=wp), contiguous, intent(in) :: sgam(:)
real(kind=wp), intent(in) :: seta
real(kind=wp), contiguous, intent(in) :: s_chi_bar(:), sp2(:)
real(kind=wp), intent(in) :: halfx, halfy, dx, dy, dz2, dV3
integer(kind=ip), intent(in) :: nspinDX, nspinDY, ntrndsi, nz2, fz2, bz2
logical, intent(in) :: qTemporal
integer(kind=ipl), intent(in) :: nLocalElecs
type(tSimulationFlags), intent(inout) :: flags

integer(kind=ipl) :: i
integer(kind=ip) :: xnode, ynode, z2node, p, p2, p3, p4, p5, p6, p7, p8
real(kind=wp) :: locx, locy, locz2, x_in1, x_in2, y_in1, y_in2, z2_in1, z2_in2
real(kind=wp) :: invdx, invdy
real(kind=wp) :: w1, w2, w3, w4, w5, w6, w7, w8
real(kind=wp) :: wx1, wx2, wx3, wx4, wx5, wx6, wx7, wx8
real(kind=wp) :: wy1, wy2, wy3, wy4, wy5, wy6, wy7, wy8
real(kind=wp) :: a1r, a2r, a3r, a4r, a5r, a6r, a7r, a8r
real(kind=wp) :: a1i, a2i, a3i, a4i, a5i, a6i, a7i, a8i
real(kind=wp) :: fr, fi, dfrx, dfix, dfry, dfiy
real(kind=wp) :: fac, c0r, c0i, c1xr, c1xi, c1yr, c1yi
logical :: qAtomic

  qAtomic = .false.
!$ qAtomic = (omp_get_num_threads() > 1)

  invdx = 1.0_wp / dx
  invdy = 1.0_wp / dy

!$OMP DO PRIVATE(xnode, ynode, z2node, p, p2, p3, p4, p5, p6, p7, p8, &
!$OMP locx, locy, locz2, x_in1, x_in2, y_in1, y_in2, z2_in1, z2_in2, &
!$OMP w1, w2, w3, w4, w5, w6, w7, w8, &
!$OMP wx1, wx2, wx3, wx4, wx5, wx6, wx7, wx8, &
!$OMP wy1, wy2, wy3, wy4, wy5, wy6, wy7, wy8, &
!$OMP a1r, a2r, a3r, a4r, a5r, a6r, a7r, a8r, &
!$OMP a1i, a2i, a3i, a4i, a5i, a6i, a7i, a8i, &
!$OMP fr, fi, dfrx, dfix, dfry, dfiy, &
!$OMP fac, c0r, c0i, c1xr, c1xi, c1yr, c1yi)
  do i = 1, nLocalElecs

    sDrive(i) = 0.0_wp

    xnode = floor( (sx(i) + halfx ) / dx)  + 1_IP
    locx = sx(i) + halfx - real(xnode  - 1_IP, kind=wp) * dx
    x_in2 = locx * invdx
    x_in1 = 1.0_wp - x_in2

    ynode = floor( (sy(i) + halfy )  / dy)  + 1_IP
    locy = sy(i) + halfy - real(ynode  - 1_IP, kind=wp) * dy
    y_in2 = locy * invdy
    y_in1 = 1.0_wp - y_in2

    z2node = floor(sz2(i)  / dz2)  + 1_IP
    locz2 = sz2(i) - real(z2node  - 1_IP, kind=wp) * dz2
    z2_in2 = locz2 / dz2
    z2_in1 = 1.0_wp - z2_in2

    if (qTemporal) then
      if (z2node >= nz2) then
        print*, "Z2 coord is too large!! with node:", z2node, &
                " and pos ", sz2(i)
        STOP
      end if
    end if

    if ((xnode >= nspinDX) .or. (xnode < 1) .or. &
        (ynode >= nspinDY) .or. (ynode < 1)) then
      flags%inner_xy_ok = .false.
      flags%parallel_arrays_ok = .false.
      cycle
    end if

    if (z2node >= bz2) then
      flags%parallel_arrays_ok = .false.
      cycle
    end if

!   Value weights w_k and their transverse derivatives wx_k = dw_k/dx, wy_k = dw_k/dy

    w1 = x_in1 * y_in1 * z2_in1
    w2 = x_in2 * y_in1 * z2_in1
    w3 = x_in1 * y_in2 * z2_in1
    w4 = x_in2 * y_in2 * z2_in1
    w5 = x_in1 * y_in1 * z2_in2
    w6 = x_in2 * y_in1 * z2_in2
    w7 = x_in1 * y_in2 * z2_in2
    w8 = x_in2 * y_in2 * z2_in2

    wx2 = y_in1 * z2_in1 * invdx
    wx1 = -wx2
    wx4 = y_in2 * z2_in1 * invdx
    wx3 = -wx4
    wx6 = y_in1 * z2_in2 * invdx
    wx5 = -wx6
    wx8 = y_in2 * z2_in2 * invdx
    wx7 = -wx8

    wy3 = x_in1 * z2_in1 * invdy
    wy1 = -wy3
    wy4 = x_in2 * z2_in1 * invdy
    wy2 = -wy4
    wy7 = x_in1 * z2_in2 * invdy
    wy5 = -wy7
    wy8 = x_in2 * z2_in2 * invdy
    wy6 = -wy8

    p = xnode + (ynode - 1_ip) * nspinDX + (z2node - fz2) * ntrndsi
    p2 = p + 1_ip
    p3 = p + nspinDX
    p4 = p + nspinDX + 1_ip
    p5 = p + ntrndsi
    p6 = p + ntrndsi + 1_ip
    p7 = p + ntrndsi + nspinDX
    p8 = p + ntrndsi + nspinDX + 1_ip

    a1r = sAr(p);  a2r = sAr(p2); a3r = sAr(p3); a4r = sAr(p4)
    a5r = sAr(p5); a6r = sAr(p6); a7r = sAr(p7); a8r = sAr(p8)
    a1i = sAi(p);  a2i = sAi(p2); a3i = sAi(p3); a4i = sAi(p4)
    a5i = sAi(p5); a6i = sAi(p6); a7i = sAi(p7); a8i = sAi(p8)

!   Gather B, dB/dx, dB/dy

    fr = w1*a1r + w2*a2r + w3*a3r + w4*a4r + w5*a5r + w6*a6r + w7*a7r + w8*a8r
    fi = w1*a1i + w2*a2i + w3*a3i + w4*a4i + w5*a5i + w6*a6i + w7*a7i + w8*a8i

    dfrx = wx1*a1r + wx2*a2r + wx3*a3r + wx4*a4r + wx5*a5r + wx6*a6r + wx7*a7r + wx8*a8r
    dfix = wx1*a1i + wx2*a2i + wx3*a3i + wx4*a4i + wx5*a5i + wx6*a6i + wx7*a7i + wx8*a8i

    dfry = wy1*a1r + wy2*a2r + wy3*a3r + wy4*a4r + wy5*a5r + wy6*a6r + wy7*a7r + wy8*a8r
    dfiy = wy1*a1i + wy2*a2i + wy3*a3i + wy4*a4i + wy5*a5i + wy6*a6i + wy7*a7i + wy8*a8i

    sDrive(i) = q0r(i) * fr + q0i(i) * fi &
              + q1xr(i) * dfrx + q1xi(i) * dfix &
              + q1yr(i) * dfry + q1yi(i) * dfiy

!   Exact transpose scatter onto the 8 nodes

    fac = (s_chi_bar(i) / dV3) * (1.0_wp + seta * sp2(i)) / sgam(i)
    c0r  = fac * q0r(i);  c0i  = fac * q0i(i)
    c1xr = fac * q1xr(i); c1xi = fac * q1xi(i)
    c1yr = fac * q1yr(i); c1yi = fac * q1yi(i)

    if (qAtomic) then

      !$OMP ATOMIC
      sDADzr(p)  = sDADzr(p)  + (w1*c0r + wx1*c1xr + wy1*c1yr)
      !$OMP ATOMIC
      sDADzr(p2) = sDADzr(p2) + (w2*c0r + wx2*c1xr + wy2*c1yr)
      !$OMP ATOMIC
      sDADzr(p3) = sDADzr(p3) + (w3*c0r + wx3*c1xr + wy3*c1yr)
      !$OMP ATOMIC
      sDADzr(p4) = sDADzr(p4) + (w4*c0r + wx4*c1xr + wy4*c1yr)
      !$OMP ATOMIC
      sDADzr(p5) = sDADzr(p5) + (w5*c0r + wx5*c1xr + wy5*c1yr)
      !$OMP ATOMIC
      sDADzr(p6) = sDADzr(p6) + (w6*c0r + wx6*c1xr + wy6*c1yr)
      !$OMP ATOMIC
      sDADzr(p7) = sDADzr(p7) + (w7*c0r + wx7*c1xr + wy7*c1yr)
      !$OMP ATOMIC
      sDADzr(p8) = sDADzr(p8) + (w8*c0r + wx8*c1xr + wy8*c1yr)

      !$OMP ATOMIC
      sDADzi(p)  = sDADzi(p)  + (w1*c0i + wx1*c1xi + wy1*c1yi)
      !$OMP ATOMIC
      sDADzi(p2) = sDADzi(p2) + (w2*c0i + wx2*c1xi + wy2*c1yi)
      !$OMP ATOMIC
      sDADzi(p3) = sDADzi(p3) + (w3*c0i + wx3*c1xi + wy3*c1yi)
      !$OMP ATOMIC
      sDADzi(p4) = sDADzi(p4) + (w4*c0i + wx4*c1xi + wy4*c1yi)
      !$OMP ATOMIC
      sDADzi(p5) = sDADzi(p5) + (w5*c0i + wx5*c1xi + wy5*c1yi)
      !$OMP ATOMIC
      sDADzi(p6) = sDADzi(p6) + (w6*c0i + wx6*c1xi + wy6*c1yi)
      !$OMP ATOMIC
      sDADzi(p7) = sDADzi(p7) + (w7*c0i + wx7*c1xi + wy7*c1yi)
      !$OMP ATOMIC
      sDADzi(p8) = sDADzi(p8) + (w8*c0i + wx8*c1xi + wy8*c1yi)

    else

      sDADzr(p)  = sDADzr(p)  + (w1*c0r + wx1*c1xr + wy1*c1yr)
      sDADzr(p2) = sDADzr(p2) + (w2*c0r + wx2*c1xr + wy2*c1yr)
      sDADzr(p3) = sDADzr(p3) + (w3*c0r + wx3*c1xr + wy3*c1yr)
      sDADzr(p4) = sDADzr(p4) + (w4*c0r + wx4*c1xr + wy4*c1yr)
      sDADzr(p5) = sDADzr(p5) + (w5*c0r + wx5*c1xr + wy5*c1yr)
      sDADzr(p6) = sDADzr(p6) + (w6*c0r + wx6*c1xr + wy6*c1yr)
      sDADzr(p7) = sDADzr(p7) + (w7*c0r + wx7*c1xr + wy7*c1yr)
      sDADzr(p8) = sDADzr(p8) + (w8*c0r + wx8*c1xr + wy8*c1yr)

      sDADzi(p)  = sDADzi(p)  + (w1*c0i + wx1*c1xi + wy1*c1yi)
      sDADzi(p2) = sDADzi(p2) + (w2*c0i + wx2*c1xi + wy2*c1yi)
      sDADzi(p3) = sDADzi(p3) + (w3*c0i + wx3*c1xi + wy3*c1yi)
      sDADzi(p4) = sDADzi(p4) + (w4*c0i + wx4*c1xi + wy4*c1yi)
      sDADzi(p5) = sDADzi(p5) + (w5*c0i + wx5*c1xi + wy5*c1yi)
      sDADzi(p6) = sDADzi(p6) + (w6*c0i + wx6*c1xi + wy6*c1yi)
      sDADzi(p7) = sDADzi(p7) + (w7*c0i + wx7*c1xi + wy7*c1yi)
      sDADzi(p8) = sDADzi(p8) + (w8*c0i + wx8*c1xi + wy8*c1yi)

    end if

  end do
!$OMP END DO

end subroutine getInteract_3D_slope_kernel


!> Interpolate the cylindrical / azimuthal-mode field A_m(r, z2) to the
!> Cartesian macroparticles and scatter their source term back onto the same
!> radial-azimuthal nodes, for one field envelope.
!>
!> Particles stay in Cartesian (x, y, px, py); (r, cos phi, sin phi) and
!> higher harmonics exp(+-i m phi) are evaluated on the fly with zero trig
!> calls via scalar angle-addition recurrence. Scatter divides by the exact
!> annular cell volume A_cell(j) * dz2, making gather and scatter exact
!> discrete adjoints for energy conservation on both uniform and stretched
!> radial grids.

subroutine getInteract_Cyl(sx, sy, sz2, sAr, sAi, sDADzr, sDADzi, &
                           spr, spi, sgam, seta, flags, field)

use rhs_vars, only: dz2, sp2, sField4ElecReal, sField4ElecImag

real(kind=wp), contiguous, intent(in) :: sx(:), sy(:), sz2(:)
real(kind=wp), contiguous, intent(in) :: sAr(:), sAi(:)
real(kind=wp), contiguous, intent(inout) :: sDADzr(:), sDADzi(:)
real(kind=wp), contiguous, intent(in) :: spr(:), spi(:), sgam(:)
real(kind=wp), intent(in) :: seta
type(tSimulationFlags), intent(inout) :: flags
type(tFieldValues), intent(in) :: field

  call getInteract_Cyl_kernel(sx, sy, sz2, sAr, sAi, sDADzr, sDADzi, &
                              sField4ElecReal, sField4ElecImag, &
                              spr, spi, sgam, seta, s_chi_bar_G, sp2, &
                              r_c_G, r_area_G, iRadialCoreNodes_G, sRadialDr0_G, &
                              dz2, nspinDR, iMaxAzimMode_G, ntrndsi_G, NZ2_G, &
                              field%fz2, field%bz2, (fieldMesh == iTemporal), &
                              procelectrons_G(1), flags)

end subroutine getInteract_Cyl


!> Inner loop of getInteract_Cyl. Exposed for direct unit testing of discrete
!> energy conservation and multi-mode gather/scatter symmetry.

subroutine getInteract_Cyl_kernel(sx, sy, sz2, sAr, sAi, sDADzr, sDADzi, &
                                  sFr, sFi, spr, spi, sgam, seta, &
                                  s_chi_bar, sp2, rCenters, rArea, nCore, dr0, &
                                  dz2, nspinDR_in, mMax, ntrndsi, nz2, fz2, bz2, &
                                  qTemporal, nLocalElecs, flags)

!$ use omp_lib, only: omp_get_num_threads

real(kind=wp), contiguous, intent(in) :: sx(:), sy(:), sz2(:)
real(kind=wp), contiguous, intent(in) :: sAr(:), sAi(:)
real(kind=wp), contiguous, intent(inout) :: sDADzr(:), sDADzi(:)
real(kind=wp), contiguous, intent(inout) :: sFr(:), sFi(:)
real(kind=wp), contiguous, intent(in) :: spr(:), spi(:), sgam(:)
real(kind=wp), intent(in) :: seta
real(kind=wp), contiguous, intent(in) :: s_chi_bar(:), sp2(:)
real(kind=wp), contiguous, intent(in) :: rCenters(:), rArea(:)
integer(kind=ip), intent(in) :: nCore, nspinDR_in, mMax, ntrndsi, nz2, fz2, bz2
real(kind=wp), intent(in) :: dr0, dz2
logical, intent(in) :: qTemporal
integer(kind=ipl), intent(in) :: nLocalElecs
type(tSimulationFlags), intent(inout) :: flags

integer(kind=ipl) :: i
integer(kind=ip) :: ir, z2node, iz0, m, im, imPos, imNeg
integer(kind=ip) :: p1, p2, p3, p4
real(kind=wp) :: r, c1, s1, cCur, sCur, cNext, locz2, z2_in1, z2_in2
real(kind=wp) :: tAxis, r_in1, r_in2, w1, w2, w3, w4
real(kind=wp) :: fr, fi, amr, ami, srcScale, sr, si, smr, smi
real(kind=wp) :: invV1, invV2
logical :: qAtomic, qNearAxis

  qAtomic = .false.
!$ qAtomic = (omp_get_num_threads() > 1)

!$OMP DO PRIVATE(ir, z2node, iz0, m, im, imPos, imNeg, p1, p2, p3, p4, &
!$OMP r, c1, s1, cCur, sCur, cNext, locz2, z2_in1, z2_in2, &
!$OMP tAxis, r_in1, r_in2, w1, w2, w3, w4, fr, fi, amr, ami, &
!$OMP srcScale, sr, si, smr, smi, invV1, invV2, qNearAxis)
  do i = 1_ipl, nLocalElecs

    r = sqrt(sx(i)*sx(i) + sy(i)*sy(i))

    z2node = floor(sz2(i) / dz2, kind=ip) + 1_ip
    locz2 = sz2(i) - real(z2node - 1_ip, kind=wp) * dz2
    z2_in2 = locz2 / dz2
    z2_in1 = 1.0_wp - z2_in2

    if (qTemporal) then
      if (z2node >= nz2) then
        print*, "Z2 coord is too large!! with node:", z2node, &
                " and pos ", sz2(i)
        STOP
      end if
    end if

    if (r >= rCenters(nspinDR_in)) then
      flags%inner_xy_ok = .false.
      flags%parallel_arrays_ok = .false.
      cycle
    end if

    if (z2node >= bz2) then
      flags%parallel_arrays_ok = .false.
      cycle
    end if

    iz0 = int(sz2(i) / dz2, kind=ip) - (fz2 - 1_ip)

    if (r < rCenters(1)) then
      qNearAxis = .true.
      ir = 1_ip
      tAxis = r / rCenters(1)
      r_in1 = 1.0_wp
      r_in2 = 0.0_wp
      invV1 = 1.0_wp / (rArea(1) * dz2)
      invV2 = 0.0_wp
    else
      qNearAxis = .false.
      ir = locateRadialCell(r, rCenters, nCore, dr0, nspinDR_in)
      r_in2 = (r - rCenters(ir)) / (rCenters(ir + 1_ip) - rCenters(ir))
      r_in1 = 1.0_wp - r_in2
      invV1 = 1.0_wp / (rArea(ir) * dz2)
      invV2 = 1.0_wp / (rArea(ir + 1_ip) * dz2)
    end if

    srcScale = s_chi_bar(i) * (1.0_wp + seta * sp2(i)) / sgam(i)
    sr = srcScale * spr(i)
    si = srcScale * spi(i)

!   --- Mode m = 0 (cos = 1, sin = 0; weight on node 1 is 1 near axis) ---

    im = mMax + 1_ip
    p1 = ir + nspinDR_in * (im - 1_ip) + ntrndsi * iz0
    p3 = p1 + ntrndsi

    if (qNearAxis) then
      w1 = z2_in1
      w2 = 0.0_wp
      w3 = z2_in2
      w4 = 0.0_wp
      fr = w1 * sAr(p1) + w3 * sAr(p3)
      fi = w1 * sAi(p1) + w3 * sAi(p3)
      call scatterPair2(sDADzr, sDADzi, p1, p3, w1 * invV1, w3 * invV1, sr, si, qAtomic)
    else
      p2 = p1 + 1_ip
      p4 = p3 + 1_ip
      w1 = r_in1 * z2_in1
      w2 = r_in2 * z2_in1
      w3 = r_in1 * z2_in2
      w4 = r_in2 * z2_in2
      fr = w1 * sAr(p1) + w2 * sAr(p2) + w3 * sAr(p3) + w4 * sAr(p4)
      fi = w1 * sAi(p1) + w2 * sAi(p2) + w3 * sAi(p3) + w4 * sAi(p4)
      call scatterPair4(sDADzr, sDADzi, p1, p2, p3, p4, &
                        w1 * invV1, w2 * invV2, w3 * invV1, w4 * invV2, sr, si, qAtomic)
    end if

!   --- Higher azimuthal modes m = +-1 .. +-mMax via scalar recurrence ---

    if (mMax >= 1_ip) then
      if (r > 0.0_wp) then
        c1 = sx(i) / r
        s1 = sy(i) / r
      else
        c1 = 1.0_wp
        s1 = 0.0_wp
      end if

      cCur = 1.0_wp
      sCur = 0.0_wp

      do m = 1_ip, mMax
        cNext = cCur * c1 - sCur * s1
        sCur  = sCur * c1 + cCur * s1
        cCur  = cNext

        imPos = mMax + 1_ip + m
        imNeg = mMax + 1_ip - m

        ! +m mode: exp(+i m phi) = (cCur, +sCur), conj = (cCur, -sCur)
        p1 = ir + nspinDR_in * (imPos - 1_ip) + ntrndsi * iz0
        p3 = p1 + ntrndsi
        smr =  sr * cCur + si * sCur
        smi = -sr * sCur + si * cCur
        if (qNearAxis) then
          w1 = tAxis * z2_in1
          w3 = tAxis * z2_in2
          amr = w1 * sAr(p1) + w3 * sAr(p3)
          ami = w1 * sAi(p1) + w3 * sAi(p3)
          call scatterPair2(sDADzr, sDADzi, p1, p3, w1 * invV1, w3 * invV1, smr, smi, qAtomic)
        else
          p2 = p1 + 1_ip
          p4 = p3 + 1_ip
          amr = w1 * sAr(p1) + w2 * sAr(p2) + w3 * sAr(p3) + w4 * sAr(p4)
          ami = w1 * sAi(p1) + w2 * sAi(p2) + w3 * sAi(p3) + w4 * sAi(p4)
          call scatterPair4(sDADzr, sDADzi, p1, p2, p3, p4, &
                            w1 * invV1, w2 * invV2, w3 * invV1, w4 * invV2, smr, smi, qAtomic)
        end if
        fr = fr + amr * cCur - ami * sCur
        fi = fi + amr * sCur + ami * cCur

        ! -m mode: exp(-i m phi) = (cCur, -sCur), conj = (cCur, +sCur)
        p1 = ir + nspinDR_in * (imNeg - 1_ip) + ntrndsi * iz0
        p3 = p1 + ntrndsi
        smr = sr * cCur - si * sCur
        smi = sr * sCur + si * cCur
        if (qNearAxis) then
          amr = w1 * sAr(p1) + w3 * sAr(p3)
          ami = w1 * sAi(p1) + w3 * sAi(p3)
          call scatterPair2(sDADzr, sDADzi, p1, p3, w1 * invV1, w3 * invV1, smr, smi, qAtomic)
        else
          p2 = p1 + 1_ip
          p4 = p3 + 1_ip
          amr = w1 * sAr(p1) + w2 * sAr(p2) + w3 * sAr(p3) + w4 * sAr(p4)
          ami = w1 * sAi(p1) + w2 * sAi(p2) + w3 * sAi(p3) + w4 * sAi(p4)
          call scatterPair4(sDADzr, sDADzi, p1, p2, p3, p4, &
                            w1 * invV1, w2 * invV2, w3 * invV1, w4 * invV2, smr, smi, qAtomic)
        end if
        fr = fr + amr * cCur + ami * sCur
        fi = fi - amr * sCur + ami * cCur
      end do
    end if

    sFr(i) = fr
    sFi(i) = fi

  end do
!$OMP END DO

end subroutine getInteract_Cyl_kernel


!> Scatter a complex source (smr, smi) onto 2 (near-axis) field nodes, with
!> !$OMP ATOMIC only when more than one OpenMP thread is active.

subroutine scatterPair2(sDADzr, sDADzi, p1, p3, c1, c3, smr, smi, qAtomic)

  real(kind=wp), contiguous, intent(inout) :: sDADzr(:), sDADzi(:)
  integer(kind=ip), intent(in) :: p1, p3
  real(kind=wp), intent(in) :: c1, c3, smr, smi
  logical, intent(in) :: qAtomic

  if (qAtomic) then
    !$OMP ATOMIC
    sDADzr(p1) = sDADzr(p1) + c1 * smr
    !$OMP ATOMIC
    sDADzr(p3) = sDADzr(p3) + c3 * smr
    !$OMP ATOMIC
    sDADzi(p1) = sDADzi(p1) + c1 * smi
    !$OMP ATOMIC
    sDADzi(p3) = sDADzi(p3) + c3 * smi
  else
    sDADzr(p1) = sDADzr(p1) + c1 * smr
    sDADzr(p3) = sDADzr(p3) + c3 * smr
    sDADzi(p1) = sDADzi(p1) + c1 * smi
    sDADzi(p3) = sDADzi(p3) + c3 * smi
  end if

end subroutine scatterPair2


!> Scatter a complex source (smr, smi) onto 4 (r, z2) field nodes, with
!> !$OMP ATOMIC only when more than one OpenMP thread is active.

subroutine scatterPair4(sDADzr, sDADzi, p1, p2, p3, p4, c1, c2, c3, c4, smr, smi, qAtomic)

  real(kind=wp), contiguous, intent(inout) :: sDADzr(:), sDADzi(:)
  integer(kind=ip), intent(in) :: p1, p2, p3, p4
  real(kind=wp), intent(in) :: c1, c2, c3, c4, smr, smi
  logical, intent(in) :: qAtomic

  if (qAtomic) then
    !$OMP ATOMIC
    sDADzr(p1) = sDADzr(p1) + c1 * smr
    !$OMP ATOMIC
    sDADzr(p2) = sDADzr(p2) + c2 * smr
    !$OMP ATOMIC
    sDADzr(p3) = sDADzr(p3) + c3 * smr
    !$OMP ATOMIC
    sDADzr(p4) = sDADzr(p4) + c4 * smr
    !$OMP ATOMIC
    sDADzi(p1) = sDADzi(p1) + c1 * smi
    !$OMP ATOMIC
    sDADzi(p2) = sDADzi(p2) + c2 * smi
    !$OMP ATOMIC
    sDADzi(p3) = sDADzi(p3) + c3 * smi
    !$OMP ATOMIC
    sDADzi(p4) = sDADzi(p4) + c4 * smi
  else
    sDADzr(p1) = sDADzr(p1) + c1 * smr
    sDADzr(p2) = sDADzr(p2) + c2 * smr
    sDADzr(p3) = sDADzr(p3) + c3 * smr
    sDADzr(p4) = sDADzr(p4) + c4 * smr
    sDADzi(p1) = sDADzi(p1) + c1 * smi
    sDADzi(p2) = sDADzi(p2) + c2 * smi
    sDADzi(p3) = sDADzi(p3) + c3 * smi
    sDADzi(p4) = sDADzi(p4) + c4 * smi
  end if

end subroutine scatterPair4

end module FiElec
