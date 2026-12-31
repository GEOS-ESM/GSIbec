module smoothrf_opt_internal_mod
  use m_kinds, only: r_kind, i_kind
  use constants, only: zero, one
  use gridmod, only: nlat, nlon
  use berror, only: ii, jj, ii1, jj1, ii2, jj2, slw, slw1, slw2, &
       nx, ny, nr, mr, ndx, ndy, ndx2, nmix, nymx, &
       hzscl, hswgt, nfg, nhscrf, ndeg, bl, bl2, be, table
  use smooth_polcarf, only: polcas_opt, polcasa_opt
  use omp_lib
  implicit none
  private
  public :: smoothrf_global_opt, destroy_smoothrf_opt

  ! Strip widths tuned for EPYC 7742 AVX2 registers and 512 KB per-core L2 cache
  integer(i_kind), parameter :: JB = 8
  integer(i_kind), parameter :: IB = 4

  ! Persistent workspaces to eliminate per-call malloc/free (-heap-arrays 32)
  logical, save :: ws_ready = .false.
  integer(i_kind), save :: ws_nlevs = 0, ws_nth = 0, ws_nx = 0, ws_ny = 0
  integer(i_kind), save :: ws_nfg = 0, ws_nlon = 0, ws_nr = -1, ws_ndeg = 0

  real(r_kind), allocatable, save :: tr_in(:,:,:), tr_mid(:,:,:), tr_out(:,:,:)
  real(r_kind), allocatable, save :: pol_in(:,:,:), pol_mid(:,:,:), pol_out(:,:,:)
  real(r_kind), allocatable, save :: pol_ll(:,:,:)

  ! Per-thread L1/L2 tile buffers
  real(r_kind), allocatable, save :: tx_pin(:,:,:), tx_pout(:,:,:)
  real(r_kind), allocatable, save :: tx_alx(:,:,:,:), tx_gap(:,:,:), tx_dep(:,:,:)
  real(r_kind), allocatable, save :: ty_p(:,:,:), ty_p1t(:,:,:)
  real(r_kind), allocatable, save :: ty_aly(:,:,:,:), ty_gap(:,:,:), ty_dep(:,:,:)

contains

  subroutine destroy_smoothrf_opt()
    if (allocated(tr_in))   deallocate(tr_in, tr_mid, tr_out)
    if (allocated(pol_in))  deallocate(pol_in, pol_mid, pol_out, pol_ll)
    if (allocated(tx_pin))  deallocate(tx_pin, tx_pout, tx_alx, tx_gap, tx_dep)
    if (allocated(ty_p))    deallocate(ty_p, ty_p1t, ty_aly, ty_gap, ty_dep)
    ws_ready = .false.
    ws_nlevs = 0
  end subroutine destroy_smoothrf_opt

  subroutine ensure_workspace(nlevs, nth)
    integer(i_kind), intent(in) :: nlevs, nth
    integer(i_kind) :: max_n1, max_n2
    integer(i_kind) :: pad_n1, pad_n2, tid, k, pk, i, j

    if (ws_ready .and. nlevs <= ws_nlevs .and. nth <= ws_nth .and. &
        nx == ws_nx .and. ny == ws_ny .and. nfg == ws_nfg .and. &
        nlon == ws_nlon .and. nr == ws_nr .and. ndeg == ws_ndeg) return

    call destroy_smoothrf_opt()

    max_n1 = max(ny, nfg)
    max_n2 = max(nx, nfg)

    ! Pad per-thread scratch extents to 4 KB OS page multiples (512 real*8 = 4096 B)
    pad_n1 = ((max_n1 + 63) / 64) * 64
    pad_n2 = ((max_n2 + 127) / 128) * 128

    allocate(tr_in(ny, nx, nlevs), tr_mid(ny, nx, nlevs), tr_out(ny, nx, nlevs))
    allocate(pol_in(nfg, nfg, 2*nlevs), pol_mid(nfg, nfg, 2*nlevs), pol_out(nfg, nfg, 2*nlevs))
    allocate(pol_ll(nlon+1, 0:nr, 2*nlevs))

    allocate(tx_pin(JB, pad_n1, nth), tx_pout(JB, pad_n1, nth))
    allocate(tx_alx(JB, ndeg, pad_n1, nth))
    allocate(tx_gap(JB, max(ndeg, 64), nth), tx_dep(JB, max(ndeg, 64), nth))

    allocate(ty_p(IB, pad_n2, nth), ty_p1t(IB, pad_n2, nth))
    ! Note: ndeg is index 2 so (1:IB, 1:ndeg, 1:n2) is contiguous for any n2 <= pad_n2
    allocate(ty_aly(IB, ndeg, pad_n2, nth))
    allocate(ty_gap(IB, max(ndeg, 128), nth), ty_dep(IB, max(ndeg, 128), nth))

    ! Parallel first-touch for NUMA locality + clearing sNaNs in padded tail lanes
    !$omp parallel private(tid, k, pk, i, j)
    tid = omp_get_thread_num() + 1

    if (tid <= nth) then
       tx_pin(:, :, tid)    = zero
       tx_pout(:, :, tid)   = zero
       tx_alx(:, :, :, tid) = zero
       tx_gap(:, :, tid)    = zero
       tx_dep(:, :, tid)    = zero

       ty_p(:, :, tid)      = zero
       ty_p1t(:, :, tid)    = zero
       ty_aly(:, :, :, tid) = zero
       ty_gap(:, :, tid)    = zero
       ty_dep(:, :, tid)    = zero
    end if

    !$omp do collapse(2) schedule(static)
    do k = 1, nlevs
       do i = 1, nx
          do j = 1, ny
             tr_in(j, i, k)  = zero
             tr_mid(j, i, k) = zero
             tr_out(j, i, k) = zero
          end do
       end do
    end do
    !$omp end do nowait

    !$omp do collapse(2) schedule(static)
    do pk = 1, 2 * nlevs
       do i = 1, nfg
          do j = 1, nfg
             pol_in(j, i, pk)  = zero
             pol_mid(j, i, pk) = zero
             pol_out(j, i, pk) = zero
          end do
       end do
    end do
    !$omp end do nowait

    !$omp do collapse(2) schedule(static)
    do pk = 1, 2 * nlevs
       do j = 0, nr
          do i = 1, nlon + 1
             pol_ll(i, j, pk) = zero
          end do
       end do
    end do
    !$omp end do
    !$omp end parallel

    ws_nlevs = nlevs
    ws_nth   = nth
    ws_nx    = nx
    ws_ny    = ny
    ws_nfg   = nfg
    ws_nlon  = nlon
    ws_nr    = nr
    ws_ndeg  = ndeg
    ws_ready = .true.
  end subroutine ensure_workspace

  !-----------------------------------------------------------------------------
  ! Stride-1 SIMD X-direction recursive filter on transposed strip (m <= JB)
  ! Preserves exact floating-point operation sequence of original rfhx0
  !-----------------------------------------------------------------------------
  pure subroutine rfhx0_strip(m, n1, nd, pin, pout, alx, be_c, gap, dep)
    integer(i_kind), intent(in)    :: m, n1, nd
    real(r_kind),    intent(in)    :: pin(JB, n1), alx(JB, nd, n1), be_c(nd)
    real(r_kind),    intent(inout) :: pout(JB, n1), gap(JB, nd), dep(JB, nd)

    integer(i_kind) :: ix, v, kr, ki
    real(r_kind)    :: bekr, beki, gakr, gaki, dekr, deki

    gap(1:m, 1:nd) = zero
    dep(1:m, 1:nd) = zero

    if (mod(nd, 2) == 1) then
       do ix = 1, n1
          !$omp simd
          do v = 1, m
             gap(v, 1)   = alx(v, 1, ix) * gap(v, 1) + be_c(1) * pin(v, ix)
             pout(v, ix) = pout(v, ix) + gap(v, 1)
          end do
          do kr = 2, nd, 2
             ki   = kr + 1
             bekr = be_c(kr)
             beki = be_c(ki)
             !$omp simd private(gakr, gaki)
             do v = 1, m
                gakr = gap(v, kr)
                gaki = gap(v, ki)
                gap(v, kr)  = alx(v, kr, ix)*gakr - alx(v, ki, ix)*gaki + bekr*pin(v, ix)
                gap(v, ki)  = alx(v, ki, ix)*gakr + alx(v, kr, ix)*gaki + beki*pin(v, ix)
                pout(v, ix) = pout(v, ix) + gap(v, kr)
             end do
          end do
       end do

       bekr = be_c(max(1, nd-1))
       beki = be_c(nd)
       do ix = n1, 1, -1
          !$omp simd
          do v = 1, m
             pout(v, ix) = pout(v, ix) + dep(v, 1)
             dep(v, 1)   = alx(v, 1, ix) * (dep(v, 1) + be_c(1) * pin(v, ix))
          end do
          do kr = 2, nd, 2
             ki = kr + 1
             !$omp simd private(dekr, deki)
             do v = 1, m
                pout(v, ix) = pout(v, ix) + dep(v, kr)
                dekr = dep(v, kr) + bekr * pin(v, ix)
                deki = dep(v, ki) + beki * pin(v, ix)
                dep(v, kr) = alx(v, kr, ix)*dekr - alx(v, ki, ix)*deki
                dep(v, ki) = alx(v, ki, ix)*dekr + alx(v, kr, ix)*deki
             end do
          end do
       end do
    else
       do kr = 1, nd, 2
          ki   = kr + 1
          bekr = be_c(kr)
          beki = be_c(ki)
          do ix = 1, n1
             !$omp simd private(gakr, gaki)
             do v = 1, m
                gakr = gap(v, kr)
                gaki = gap(v, ki)
                gap(v, kr)  = alx(v, kr, ix)*gakr - alx(v, ki, ix)*gaki + bekr*pin(v, ix)
                gap(v, ki)  = alx(v, ki, ix)*gakr + alx(v, kr, ix)*gaki + beki*pin(v, ix)
                pout(v, ix) = pout(v, ix) + gap(v, kr)
             end do
          end do
          do ix = n1, 1, -1
             !$omp simd private(dekr, deki)
             do v = 1, m
                pout(v, ix) = pout(v, ix) + dep(v, kr)
                dekr = dep(v, kr) + bekr * pin(v, ix)
                deki = dep(v, ki) + beki * pin(v, ix)
                dep(v, kr) = alx(v, kr, ix)*dekr - alx(v, ki, ix)*deki
                dep(v, ki) = alx(v, ki, ix)*dekr + alx(v, kr, ix)*deki
             end do
          end do
       end do
    end if
  end subroutine rfhx0_strip

  !-----------------------------------------------------------------------------
  ! Stride-1 SIMD Y-direction recursive filter on L2-resident row strip (m <= IB)
  !-----------------------------------------------------------------------------
  pure subroutine rfhy_strip(m, n2, nd, pin, pout, aly, be_c, gap, dep)
    integer(i_kind), intent(in)    :: m, n2, nd
    real(r_kind),    intent(in)    :: pin(IB, n2), aly(IB, nd, n2), be_c(nd)
    real(r_kind),    intent(out)   :: pout(IB, n2)
    real(r_kind),    intent(inout) :: gap(IB, nd), dep(IB, nd)

    integer(i_kind) :: iy, v, kr, ki
    real(r_kind)    :: bekr, beki, gakr, gaki, dekr, deki

    gap(1:m, 1:nd) = zero
    dep(1:m, 1:nd) = zero

    if (mod(nd, 2) == 1) then
       do iy = 1, n2
          !$omp simd
          do v = 1, m
             gap(v, 1)   = aly(v, 1, iy) * gap(v, 1) + be_c(1) * pin(v, iy)
             pout(v, iy) = gap(v, 1)
          end do
          do kr = 2, nd, 2
             ki   = kr + 1
             bekr = be_c(kr)
             beki = be_c(ki)
             !$omp simd private(gakr, gaki)
             do v = 1, m
                gakr = gap(v, kr)
                gaki = gap(v, ki)
                gap(v, kr)  = aly(v, kr, iy)*gakr - aly(v, ki, iy)*gaki + bekr*pin(v, iy)
                gap(v, ki)  = aly(v, ki, iy)*gakr + aly(v, kr, iy)*gaki + beki*pin(v, iy)
                pout(v, iy) = pout(v, iy) + gap(v, kr)
             end do
          end do
       end do

       do iy = n2, 1, -1
          !$omp simd
          do v = 1, m
             pout(v, iy) = pout(v, iy) + dep(v, 1)
             dep(v, 1)   = aly(v, 1, iy) * (dep(v, 1) + be_c(1) * pin(v, iy))
          end do
          do kr = 2, nd, 2
             ki   = kr + 1
             bekr = be_c(kr)
             beki = be_c(ki)
             !$omp simd private(dekr, deki)
             do v = 1, m
                pout(v, iy) = pout(v, iy) + dep(v, kr)
                dekr = dep(v, kr) + bekr * pin(v, iy)
                deki = dep(v, ki) + beki * pin(v, iy)
                dep(v, kr) = aly(v, kr, iy)*dekr - aly(v, ki, iy)*deki
                dep(v, ki) = aly(v, ki, iy)*dekr + aly(v, kr, iy)*deki
             end do
          end do
       end do
    else
       do iy = 1, n2
          pout(1:m, iy) = zero
          do kr = 1, nd, 2
             ki   = kr + 1
             bekr = be_c(kr)
             beki = be_c(ki)
             !$omp simd private(gakr, gaki)
             do v = 1, m
                gakr = gap(v, kr)
                gaki = gap(v, ki)
                gap(v, kr)  = aly(v, kr, iy)*gakr - aly(v, ki, iy)*gaki + bekr*pin(v, iy)
                gap(v, ki)  = aly(v, ki, iy)*gakr + aly(v, kr, iy)*gaki + beki*pin(v, iy)
                pout(v, iy) = pout(v, iy) + gap(v, kr)
             end do
          end do
       end do

       do iy = n2, 1, -1
          do kr = 1, nd, 2
             ki   = kr + 1
             bekr = be_c(kr)
             beki = be_c(ki)
             !$omp simd private(dekr, deki)
             do v = 1, m
                pout(v, iy) = pout(v, iy) + dep(v, kr)
                dekr = dep(v, kr) + bekr * pin(v, iy)
                deki = dep(v, ki) + beki * pin(v, iy)
                dep(v, kr) = aly(v, kr, iy)*dekr - aly(v, ki, iy)*deki
                dep(v, ki) = aly(v, ki, iy)*dekr + aly(v, kr, iy)*deki
             end do
          end do
       end do
    end if
  end subroutine rfhy_strip

  !-----------------------------------------------------------------------------
  ! Optimized global smoothrf execution (norsp > 0)
  !-----------------------------------------------------------------------------
  subroutine smoothrf_global_opt(work, nlevs)
    integer(i_kind), intent(in)    :: nlevs
    real(r_kind),    intent(inout) :: work(nlat, nlon, nlevs)

    real(r_kind)    :: totwgt(nhscrf)
    integer(i_kind) :: nth, tid, k, pk, i, j, jblk, iblk, m, n, ix, iy, v, im, idx
    integer(i_kind) :: src_lon, lat, lat_src
    real(r_kind)    :: w_x, w_y, tr_v

    if (nlevs <= 0) return

    nth = max(1, omp_get_max_threads())
    call ensure_workspace(nlevs, nth)

    do j = 1, nhscrf
       totwgt(j) = hswgt(j) * hzscl(j) * hzscl(j)
    end do

    !$omp parallel private(tid, k, pk, i, j, jblk, iblk, m, n, ix, iy, v, im, idx, &
    !$omp                  src_lon, lat, lat_src, w_x, w_y, tr_v)
    tid = omp_get_thread_num() + 1

    ! 1. Fused Tropical Extraction & Blending (grid2tr)
    !$omp do collapse(2) schedule(static)
    do k = 1, nlevs
       do i = 1, nx
          if (i <= ndx) then
             src_lon = i - ndx + nlon
          else if (i <= nx - ndx) then
             src_lon = i - ndx
          else
             src_lon = i - (nx - ndx)
          end if

          if (i <= ndx2) then
             w_x = bl(ndx2 + 1 - i)
             do j = 1, nmix
                tr_in(j, i, k) = (work(j + ndy, src_lon, k) * w_x) * bl2(nmix + 1 - j)
             end do
             do j = nmix + 1, nymx
                tr_in(j, i, k) = work(j + ndy, src_lon, k) * w_x
             end do
             do j = nymx + 1, ny
                tr_in(j, i, k) = (work(j + ndy, src_lon, k) * w_x) * bl2(j - nymx)
             end do
          else if (i > nx - ndx2) then
             w_x = bl(i - (nx - ndx2))
             do j = 1, nmix
                tr_in(j, i, k) = (work(j + ndy, src_lon, k) * w_x) * bl2(nmix + 1 - j)
             end do
             do j = nmix + 1, nymx
                tr_in(j, i, k) = work(j + ndy, src_lon, k) * w_x
             end do
             do j = nymx + 1, ny
                tr_in(j, i, k) = (work(j + ndy, src_lon, k) * w_x) * bl2(j - nymx)
             end do
          else
             do j = 1, nmix
                tr_in(j, i, k) = work(j + ndy, src_lon, k) * bl2(nmix + 1 - j)
             end do
             do j = nmix + 1, nymx
                tr_in(j, i, k) = work(j + ndy, src_lon, k)
             end do
             do j = nymx + 1, ny
                tr_in(j, i, k) = work(j + ndy, src_lon, k) * bl2(j - nymx)
             end do
          end if
       end do
    end do
    !$omp end do nowait

    ! 2. Fused Polar Extraction & Blending (grid2nh & grid2sh)
    !$omp do collapse(2) schedule(static)
    do pk = 1, 2 * nlevs
       do j = mr, nr
          if (pk <= nlevs) then
             k = pk
             lat_src = nlat - j
          else
             k = pk - nlevs
             lat_src = j + 1
          end if

          if (j >= ndy) then
             w_y = bl2(j - ndy + 1)
             do i = 1, nlon
                pol_ll(i, j, pk) = work(lat_src, i, k) * w_y
             end do
          else
             do i = 1, nlon
                pol_ll(i, j, pk) = work(lat_src, i, k)
             end do
          end if
          pol_ll(nlon + 1, j, pk) = zero
       end do
    end do
    !$omp end do

    !$omp do schedule(static)
    do pk = 1, 2 * nlevs
       call polcasa_opt(pol_in(1, 1, pk), pol_ll(1, 0, pk))
    end do
    !$omp end do

    ! 3. Strip-Mined SIMD Recursive Filters Across All Scales (n = 1..nhscrf)
    do n = 1, nhscrf

       ! 3a. Tropical Pass X1 (tr_in -> tr_mid)
       !$omp do collapse(2) schedule(static)
       do k = 1, nlevs
          do jblk = 1, nx, JB
             m = min(JB, nx - jblk + 1)
             do ix = 1, ny
                do v = 1, m
                   tx_pin(v, ix, tid)  = tr_in(ix, jblk + v - 1, k)
                   tx_pout(v, ix, tid) = zero
                   idx = ii(ix, jblk + v - 1, n, k)
                   do im = 1, ndeg
                      tx_alx(v, im, ix, tid) = table(idx, im)
                   end do
                end do
             end do
             call rfhx0_strip(m, ny, ndeg, tx_pin(1,1,tid), tx_pout(1,1,tid), &
                              tx_alx(1,1,1,tid), be, tx_gap(1,1,tid), tx_dep(1,1,tid))
             do v = 1, m
                do ix = 1, ny
                   tr_mid(ix, jblk + v - 1, k) = tx_pout(v, ix, tid)
                end do
             end do
          end do
       end do
       !$omp end do nowait

       ! 3b. Polar Pass X1 (pol_in -> pol_mid)
       !$omp do collapse(2) schedule(static)
       do pk = 1, 2 * nlevs
          do jblk = 1, nfg, JB
             m = min(JB, nfg - jblk + 1)
             if (pk <= nlevs) then
                k = pk
                do ix = 1, nfg
                   do v = 1, m
                      tx_pin(v, ix, tid)  = pol_in(ix, jblk + v - 1, pk)
                      tx_pout(v, ix, tid) = zero
                      idx = ii1(ix, jblk + v - 1, n, k)
                      do im = 1, ndeg
                         tx_alx(v, im, ix, tid) = table(idx, im)
                      end do
                   end do
                end do
             else
                k = pk - nlevs
                do ix = 1, nfg
                   do v = 1, m
                      tx_pin(v, ix, tid)  = pol_in(ix, jblk + v - 1, pk)
                      tx_pout(v, ix, tid) = zero
                      idx = ii2(ix, jblk + v - 1, n, k)
                      do im = 1, ndeg
                         tx_alx(v, im, ix, tid) = table(idx, im)
                      end do
                   end do
                end do
             end if
             call rfhx0_strip(m, nfg, ndeg, tx_pin(1,1,tid), tx_pout(1,1,tid), &
                              tx_alx(1,1,1,tid), be, tx_gap(1,1,tid), tx_dep(1,1,tid))
             do v = 1, m
                do ix = 1, nfg
                   pol_mid(ix, jblk + v - 1, pk) = tx_pout(v, ix, tid)
                end do
             end do
          end do
       end do
       !$omp end do

       ! 3c. Tropical Fused Pass Y (rfhyt + scale + rfhy in L2 cache)
       !$omp do collapse(2) schedule(static)
       do k = 1, nlevs
          do iblk = 1, ny, IB
             m = min(IB, ny - iblk + 1)
             do iy = 1, nx
                do v = 1, m
                   ty_p(v, iy, tid) = tr_mid(iblk + v - 1, iy, k)
                   idx = jj(iblk + v - 1, iy, n, k)
                   do im = 1, ndeg
                      ty_aly(v, im, iy, tid) = table(idx, im)
                   end do
                end do
             end do
             call rfhy_strip(m, nx, ndeg, ty_p(1,1,tid), ty_p1t(1,1,tid), &
                             ty_aly(1,1,1,tid), be, ty_gap(1,1,tid), ty_dep(1,1,tid))
             do iy = 1, nx
                !$omp simd
                do v = 1, m
                   ty_p1t(v, iy, tid) = (ty_p1t(v, iy, tid) * &
                        slw((iblk + v - 1) + (iy - 1)*ny, k)) * totwgt(n)
                end do
             end do
             call rfhy_strip(m, nx, ndeg, ty_p1t(1,1,tid), ty_p(1,1,tid), &
                             ty_aly(1,1,1,tid), be, ty_gap(1,1,tid), ty_dep(1,1,tid))
             do iy = 1, nx
                do v = 1, m
                   tr_mid(iblk + v - 1, iy, k) = ty_p(v, iy, tid)
                end do
             end do
          end do
       end do
       !$omp end do nowait

       ! 3d. Polar Fused Pass Y (rfhyt + scale + rfhy in L2 cache)
       !$omp do collapse(2) schedule(static)
       do pk = 1, 2 * nlevs
          do iblk = 1, nfg, IB
             m = min(IB, nfg - iblk + 1)
             do iy = 1, nfg
                do v = 1, m
                   ty_p(v, iy, tid) = pol_mid(iblk + v - 1, iy, pk)
                end do
             end do
             if (pk <= nlevs) then
                k = pk
                do iy = 1, nfg
                   do v = 1, m
                      idx = jj1(iblk + v - 1, iy, n, k)
                      do im = 1, ndeg
                         ty_aly(v, im, iy, tid) = table(idx, im)
                      end do
                   end do
                end do
                call rfhy_strip(m, nfg, ndeg, ty_p(1,1,tid), ty_p1t(1,1,tid), &
                                ty_aly(1,1,1,tid), be, ty_gap(1,1,tid), ty_dep(1,1,tid))
                do iy = 1, nfg
                   !$omp simd
                   do v = 1, m
                      ty_p1t(v, iy, tid) = (ty_p1t(v, iy, tid) * &
                           slw1((iblk + v - 1) + (iy - 1)*nfg, k)) * totwgt(n)
                   end do
                end do
             else
                k = pk - nlevs
                do iy = 1, nfg
                   do v = 1, m
                      idx = jj2(iblk + v - 1, iy, n, k)
                      do im = 1, ndeg
                         ty_aly(v, im, iy, tid) = table(idx, im)
                      end do
                   end do
                end do
                call rfhy_strip(m, nfg, ndeg, ty_p(1,1,tid), ty_p1t(1,1,tid), &
                                ty_aly(1,1,1,tid), be, ty_gap(1,1,tid), ty_dep(1,1,tid))
                do iy = 1, nfg
                   !$omp simd
                   do v = 1, m
                      ty_p1t(v, iy, tid) = (ty_p1t(v, iy, tid) * &
                           slw2((iblk + v - 1) + (iy - 1)*nfg, k)) * totwgt(n)
                   end do
                end do
             end if
             call rfhy_strip(m, nfg, ndeg, ty_p1t(1,1,tid), ty_p(1,1,tid), &
                             ty_aly(1,1,1,tid), be, ty_gap(1,1,tid), ty_dep(1,1,tid))
             do iy = 1, nfg
                do v = 1, m
                   pol_mid(iblk + v - 1, iy, pk) = ty_p(v, iy, tid)
                end do
             end do
          end do
       end do
       !$omp end do

       ! 3e. Tropical Pass X2 (tr_mid -> accumulate into tr_out)
       !$omp do collapse(2) schedule(static)
       do k = 1, nlevs
          do jblk = 1, nx, JB
             m = min(JB, nx - jblk + 1)
             if (n == 1) then
                do ix = 1, ny
                   do v = 1, m
                      tx_pin(v, ix, tid)  = tr_mid(ix, jblk + v - 1, k)
                      tx_pout(v, ix, tid) = zero
                      idx = ii(ix, jblk + v - 1, n, k)
                      do im = 1, ndeg
                         tx_alx(v, im, ix, tid) = table(idx, im)
                      end do
                   end do
                end do
             else
                do ix = 1, ny
                   do v = 1, m
                      tx_pin(v, ix, tid)  = tr_mid(ix, jblk + v - 1, k)
                      tx_pout(v, ix, tid) = tr_out(ix, jblk + v - 1, k)
                      idx = ii(ix, jblk + v - 1, n, k)
                      do im = 1, ndeg
                         tx_alx(v, im, ix, tid) = table(idx, im)
                      end do
                   end do
                end do
             end if
             call rfhx0_strip(m, ny, ndeg, tx_pin(1,1,tid), tx_pout(1,1,tid), &
                              tx_alx(1,1,1,tid), be, tx_gap(1,1,tid), tx_dep(1,1,tid))
             do v = 1, m
                do ix = 1, ny
                   tr_out(ix, jblk + v - 1, k) = tx_pout(v, ix, tid)
                end do
             end do
          end do
       end do
       !$omp end do nowait

       ! 3f. Polar Pass X2 (pol_mid -> accumulate into pol_out)
       !$omp do collapse(2) schedule(static)
       do pk = 1, 2 * nlevs
          do jblk = 1, nfg, JB
             m = min(JB, nfg - jblk + 1)
             if (pk <= nlevs) then
                k = pk
                if (n == 1) then
                   do ix = 1, nfg
                      do v = 1, m
                         tx_pin(v, ix, tid)  = pol_mid(ix, jblk + v - 1, pk)
                         tx_pout(v, ix, tid) = zero
                         idx = ii1(ix, jblk + v - 1, n, k)
                         do im = 1, ndeg
                            tx_alx(v, im, ix, tid) = table(idx, im)
                         end do
                      end do
                   end do
                else
                   do ix = 1, nfg
                      do v = 1, m
                         tx_pin(v, ix, tid)  = pol_mid(ix, jblk + v - 1, pk)
                         tx_pout(v, ix, tid) = pol_out(ix, jblk + v - 1, pk)
                         idx = ii1(ix, jblk + v - 1, n, k)
                         do im = 1, ndeg
                            tx_alx(v, im, ix, tid) = table(idx, im)
                         end do
                      end do
                   end do
                end if
             else
                k = pk - nlevs
                if (n == 1) then
                   do ix = 1, nfg
                      do v = 1, m
                         tx_pin(v, ix, tid)  = pol_mid(ix, jblk + v - 1, pk)
                         tx_pout(v, ix, tid) = zero
                         idx = ii2(ix, jblk + v - 1, n, k)
                         do im = 1, ndeg
                            tx_alx(v, im, ix, tid) = table(idx, im)
                         end do
                      end do
                   end do
                else
                   do ix = 1, nfg
                      do v = 1, m
                         tx_pin(v, ix, tid)  = pol_mid(ix, jblk + v - 1, pk)
                         tx_pout(v, ix, tid) = pol_out(ix, jblk + v - 1, pk)
                         idx = ii2(ix, jblk + v - 1, n, k)
                         do im = 1, ndeg
                            tx_alx(v, im, ix, tid) = table(idx, im)
                         end do
                      end do
                   end do
                end if
             end if
             call rfhx0_strip(m, nfg, ndeg, tx_pin(1,1,tid), tx_pout(1,1,tid), &
                              tx_alx(1,1,1,tid), be, tx_gap(1,1,tid), tx_dep(1,1,tid))
             do v = 1, m
                do ix = 1, nfg
                   pol_out(ix, jblk + v - 1, pk) = tx_pout(v, ix, tid)
                end do
             end do
          end do
       end do
       !$omp end do

    end do ! n = 1, nhscrf

    ! 4. Adjoint Blending & Polar Spline Gather
    !$omp do collapse(2) schedule(static)
    do k = 1, nlevs
       do i = 1, nx
          if (i <= ndx2) then
             w_x = bl(ndx2 + 1 - i)
             do j = 1, nmix
                tr_out(j, i, k) = (tr_out(j, i, k) * w_x) * bl2(nmix + 1 - j)
             end do
             do j = nmix + 1, nymx
                tr_out(j, i, k) = tr_out(j, i, k) * w_x
             end do
             do j = nymx + 1, ny
                tr_out(j, i, k) = (tr_out(j, i, k) * w_x) * bl2(j - nymx)
             end do
          else if (i > nx - ndx2) then
             w_x = bl(i - (nx - ndx2))
             do j = 1, nmix
                tr_out(j, i, k) = (tr_out(j, i, k) * w_x) * bl2(nmix + 1 - j)
             end do
             do j = nmix + 1, nymx
                tr_out(j, i, k) = tr_out(j, i, k) * w_x
             end do
             do j = nymx + 1, ny
                tr_out(j, i, k) = (tr_out(j, i, k) * w_x) * bl2(j - nymx)
             end do
          else
             do j = 1, nmix
                tr_out(j, i, k) = tr_out(j, i, k) * bl2(nmix + 1 - j)
             end do
             do j = nymx + 1, ny
                tr_out(j, i, k) = tr_out(j, i, k) * bl2(j - nymx)
             end do
          end if
       end do
    end do
    !$omp end do nowait

    !$omp do collapse(2) schedule(static)
    do pk = 1, 2 * nlevs
       do i = 0, nr
          w_y = one
          if (i >= ndy) w_y = bl2(i - ndy + 1)
          call polcas_opt(pol_out(1, 1, pk), pol_ll(1, 0, pk), i, ndy, w_y)
       end do
    end do
    !$omp end do

    ! 5. Fused Parallel Global Writeback directly into work (zero workout array)
    !$omp do collapse(2) schedule(static)
    do k = 1, nlevs
       do i = 1, nlon
          ! Band 1: Pure South Pole (1 .. ndy)
          do lat = 1, ndy
             work(lat, i, k) = pol_ll(i, lat - 1, nlevs + k)
          end do

          ! Band 2..4: Tropical & Polar overlap / interior
          if (i <= ndx) then
             do lat = ndy + 1, nr + 1
                j = lat - ndy
                tr_v = tr_out(j, nx - ndx + i, k) + tr_out(j, i + ndx, k)
                work(lat, i, k) = tr_v + pol_ll(i, lat - 1, nlevs + k)
             end do
             do lat = nr + 2, nlat - nr - 1
                j = lat - ndy
                work(lat, i, k) = tr_out(j, nx - ndx + i, k) + tr_out(j, i + ndx, k)
             end do
             do lat = nlat - nr, ndy + ny
                j = lat - ndy
                tr_v = tr_out(j, nx - ndx + i, k) + tr_out(j, i + ndx, k)
                work(lat, i, k) = tr_v + pol_ll(i, nlat - lat, k)
             end do
          else if (i > nlon - ndx) then
             do lat = ndy + 1, nr + 1
                j = lat - ndy
                tr_v = tr_out(j, i - nlon + ndx, k) + tr_out(j, i + ndx, k)
                work(lat, i, k) = tr_v + pol_ll(i, lat - 1, nlevs + k)
             end do
             do lat = nr + 2, nlat - nr - 1
                j = lat - ndy
                work(lat, i, k) = tr_out(j, i - nlon + ndx, k) + tr_out(j, i + ndx, k)
             end do
             do lat = nlat - nr, ndy + ny
                j = lat - ndy
                tr_v = tr_out(j, i - nlon + ndx, k) + tr_out(j, i + ndx, k)
                work(lat, i, k) = tr_v + pol_ll(i, nlat - lat, k)
             end do
          else
             do lat = ndy + 1, nr + 1
                j = lat - ndy
                work(lat, i, k) = tr_out(j, i + ndx, k) + pol_ll(i, lat - 1, nlevs + k)
             end do
             do lat = nr + 2, nlat - nr - 1
                j = lat - ndy
                work(lat, i, k) = tr_out(j, i + ndx, k)
             end do
             do lat = nlat - nr, ndy + ny
                j = lat - ndy
                work(lat, i, k) = tr_out(j, i + ndx, k) + pol_ll(i, nlat - lat, k)
             end do
          end if

          ! Band 5: Pure North Pole (ndy+ny+1 .. nlat)
          do lat = ndy + ny + 1, nlat
             work(lat, i, k) = pol_ll(i, nlat - lat, k)
          end do
       end do
    end do
    !$omp end do
    !$omp end parallel

  end subroutine smoothrf_global_opt

end module smoothrf_opt_internal_mod

subroutine destroy_smoothrf_opt_ws()
  use smoothrf_opt_internal_mod, only: destroy_smoothrf_opt
  implicit none
  call destroy_smoothrf_opt()
end subroutine destroy_smoothrf_opt_ws

subroutine smoothrf(work,nlevs)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    smoothrf    perform horizontal part of background error
!   prgmmr: wu               org: np22                date: 2000-03-15
!
! abstract: smoothrf perform horizontal part of background error
!
! program history log:
!   2000-03-15  wu
!   2004-05-06  derber - combine regional, add multiple layers
!   2004-08-27  kleist - new berror variable
!   2004-10-26  wu - give smallest RF half weight for regional wind variables
!   2004-11-03  treadon - pass horizontal scale weighting factors through berror
!   2004-11-22  derber - add openMP
!   2005-03-09  wgu/kleist - square hzscl in totwgt calculation
!   2005-05-27  kleist/parrish - add option to use new patch interpolation
!                  if (norsp==0) will default to polar cascade
!   2005-11-16  wgu - set nmix=nr+1+(ny-nlat)/2 to make sure
!                  nmix+nrmxb=nr no matter what number nlat is.   
!   2010-05-05  derber create diag2tr - diag2nh -diag2sh routines to simplify smoothrf routines
!   2010-05-22  todling - remove implicit ordering requirement in nvar_id
!   2010-10-08  derber - optimize and clean up
!
!   input argument list:
!     work     - horizontal fields to be smoothed
!     nlevs    - number of vertical levels for smoothing
!
!   output argument list:
!     work     - smoothed horizontal field
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!$$$
  use m_kinds, only: r_kind,i_kind
  use gridmod, only: nlat,nlon,regional
  use constants, only: zero,half
  use berror, only: ii,jj,ii1,jj1,ii2,jj2,slw,slw1,slw2, &
       nx,ny,nf,hzscl,hswgt,nfg,nhscrf
  use control_vectors, only:  nrf_var
  use m_mpimod, only:  nvar_id
  use smooth_polcarf, only: smooth_polcas,smooth_polcasa,norsp,use_smoothrf_opt
  use smoothrf_opt_internal_mod, only: smoothrf_global_opt
  implicit none

! Declare passed variables
  integer(i_kind)                        ,intent(in   ) :: nlevs
  real(r_kind),dimension(nlat,nlon,nlevs),intent(inout) :: work

! Declare local variables
  integer(i_kind) j,i
  integer(i_kind) k,kk,kkk

  real(r_kind),dimension(nhscrf):: totwgt
  real(r_kind),allocatable,dimension(:,:) :: pall
  real(r_kind),allocatable,dimension(:,:,:) :: workout


! Regional case
  if(regional)then
!$omp parallel do  schedule(dynamic,1) private(k,j,totwgt), &
!$omp  shared(nlevs,hswgt,hzscl,nrf_var,nvar_id,work,nx,ny,ii,jj,slw,nhscrf),default(none)
     do k=1,nlevs

!       apply horizontal recursive filters
        do j=1,nhscrf
           totwgt(j)=hswgt(j)*hzscl(j)*hzscl(j)
        end do
        
        if(nrf_var(nvar_id(k))=='sf'.or.nrf_var(nvar_id(k))=='vp')then
           totwgt(3)=half*totwgt(3)
        end if
        
        call rfxyyx(work(1,1,k),ny,nx,ii(1,1,1,k),&
             jj(1,1,1,k),slw(1,k),totwgt)
        
     end do

! Global case
  else

     if (use_smoothrf_opt .and. norsp > 0) then
        call smoothrf_global_opt(work, nlevs)
        return
     end if

     allocate(workout(nlat,nlon,3*nlevs))

     do j=1,nhscrf
        totwgt(j)=hswgt(j)*hzscl(j)*hzscl(j)
     end do
     
!$omp parallel do  schedule(dynamic,1) private(kk) &
!$omp private(i,j,k,kkk,pall), &
!$omp shared(nlevs,workout,nx,ny,ii,jj,slw,nhscrf,nf,nfg,totwgt, &
!$omp        ii2,slw1,slw2,jj2,jj1,nlat,nlon,ii1,work),default(none)
     do kk=1,3*nlevs

        k=(kk-1)/3+1
        kkk=mod(kk-1,3)+1

        do j=1,nlon
          do i=1,nlat
            workout(i,j,kk)=zero
          end do
        end do

!       Recursive filter applications

        if(kkk == 1)then

!         equatorial/mid-latitude band
          allocate(pall(ny,nx))
          call grid2tr(work(1,1,k),pall)
          call rfxyyx(pall,ny,nx,ii(1,1,1,k),jj(1,1,1,k),slw(1,k),totwgt)
          call grid2tr_ad(workout(1,1,kk),pall)
          deallocate(pall)

        else if(kkk == 2)then

!         North pole patch --interpolate - recursive filter - adjoint interpolate
          allocate(pall(-nf:nf,-nf:nf))
          call grid2nh(work(1,1,k),pall)
          call rfxyyx(pall,nfg,nfg,ii1(1,1,1,k),jj1(1,1,1,k),slw1(1,k),totwgt)
          call grid2nh_ad(workout(1,1,kk),pall)
          deallocate(pall)
 
        else if (kkk == 3)then

!         South pole patch --interpolate - recursive filter - adjoint interpolate
          allocate(pall(-nf:nf,-nf:nf))
          call grid2sh(work(1,1,k),pall)
          call rfxyyx(pall,nfg,nfg,ii2(1,1,1,k),jj2(1,1,1,k),slw2(1,k),totwgt)
          call grid2sh_ad(workout(1,1,kk),pall)
          deallocate(pall)

        end if
        
!    End of kk loop over 3*nlevs
     end do

!    Sum up three different patches  for each level
     do kk=1,nlevs
       kkk=(kk-1)*3
       do j=1,nlon
         do i=1,nlat
           work(i,j,kk)=workout(i,j,kkk+1) + workout(i,j,kkk+2) + &
                        workout(i,j,kkk+3)
         end do
       end do
     end do

     deallocate(workout)

! End of global block
  end if

  return
end subroutine smoothrf

subroutine grid2tr(work,p1all)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    grid2tr    perform transformation from grid to tropics patch
!   prgmmr: derber           org: np2                date: 2010-04-29
!
! abstract: grid2tr perform transformation from grid to tropics patch
!
! program history log:
!   2010-04-29  derber
!   input argument list:
!     work     - horizontal field to be transformed
!
!   output argument list:
!     p1all    - output tropics field
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!$$$
  use m_kinds, only: r_kind,i_kind
  use gridmod, only: nlat,nlon
  use constants, only: zero
  use berror, only: bl,bl2,nx,ny,ndy,ndx,nmix,ndx2,nymx
  implicit none

! Declare passed variables
  real(r_kind),dimension(nlat,nlon),intent(in)  :: work
  real(r_kind),dimension(ny,nx),intent(out)     :: p1all

! Declare local variables
  integer(i_kind) j,i,i2,i1,j1

! -----------------------------------------------------------------------------
  do j=1,nx
     do i=1,ny
        p1all(i,j)=zero
     end do
  end do
! Extract central patch (band) from full grid (work --> p1)
! Blending zones
  do i=1,ndx
     i1=i-ndx+nlon
     i2=nx-ndx+i
     do j=1,ny
        j1=j+ndy
        p1all(j,i) =work(j1,i1)      ! left (west) blending zone
        p1all(j,i2)=work(j1,i)       ! right (east) blending zone
     enddo
  enddo

! Middle zone (no blending)
  do i=ndx+1,nx-ndx
     i1=i-ndx
     do j=1,ny
        p1all(j,i)=work(j+ndy,i1)
     enddo
  enddo

! Apply blending coefficients to central patch
  do i=1,ndx2
     i1=ndx2+1-i
     i2=nx-ndx2+i
     do j=1,ny
        p1all(j,i) =p1all(j,i) *bl(i1)  ! left (west) blending zone
        p1all(j,i2)=p1all(j,i2)*bl(i)   ! right (east) blending zone
     enddo
  enddo

! bl2 of p1
  do i=1,nx
     do j=1,nmix
        p1all(j,i)=p1all(j,i)*bl2(nmix+1-j)
     enddo
     do j=nymx+1,ny
        p1all(j,i)=p1all(j,i)*bl2(j-nymx)
     enddo
  enddo


  return
end subroutine grid2tr

subroutine grid2tr_ad(work,p1all)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    grid2tr    perform adjoint of transformation from grid to tropics patch
!   prgmmr: derber           org: np2                date: 2010-04-29
!
! abstract: grid2tr perform adjoint of transformation from grid to tropics patch
!
! program history log:
!   2010-04-29  derber
!   input argument list:
!     p1all    - input nh field
!
!   output argument list:
!     work     - horizontal field to be transformed
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!$$$
  use m_kinds, only: r_kind,i_kind
  use gridmod, only: nlat,nlon
  use constants, only: zero
  use berror, only: bl,bl2,nx,ny,ndx,ndy,ndx2,nmix,nymx
  implicit none

! Declare passed variables
  real(r_kind),dimension(nlat,nlon),intent(inout)  :: work
  real(r_kind),dimension(ny,nx),intent(inout)      :: p1all

! Declare local variables
  integer(i_kind) j,i,i2,i1,j1

! -----------------------------------------------------------------------------

! Equatorial patch
! Adjoint of central patch blending on left/right sides of patch
  do i=1,ndx2
     i1=ndx2+1-i
     i2=nx-ndx2+i
     do j=1,ny
        p1all(j,i) =p1all(j,i) *bl(i1)   ! left (west) blending zone
        p1all(j,i2)=p1all(j,i2)*bl(i)    ! right (east) blending zone
     enddo
  enddo

! bl2 of p1
  do i=1,nx
     do j=1,nmix
        p1all(j,i)=p1all(j,i)*bl2(nmix+1-j)
     enddo
     do j=nymx+1,ny
        p1all(j,i)=p1all(j,i)*bl2(j-nymx)
     enddo
  enddo

!   Adjoint of transfer between central band and full grid (p1 --> work)
  do i=1,ndx
     i1=i-ndx+nlon
     i2=nx-ndx+i
     do j=1,ny
        j1=j+ndy
        work(j1,i1)=work(j1,i1)+p1all(j,i)  ! left (west) blending zone
        work(j1,i) =work(j1,i) +p1all(j,i2) ! right (east) blending zone
     enddo
  enddo

! Middle zone (no blending)
  do i=ndx+1,nx-ndx
     i1=i-ndx
     do j=1,ny
        j1=j+ndy
        work(j1,i1)=work(j1,i1)+p1all(j,i)
     enddo
  enddo

  return
end subroutine grid2tr_ad
subroutine grid2nh(work,pall)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    grid2nh    perform transformation from grid to nh patch
!   prgmmr: derber           org: np2                date: 2010-04-29
!
! abstract: grid2nh perform transformation from grid to nh patch
!
! program history log:
!   2010-04-29  derber
!   input argument list:
!     work     - horizontal field to be transformed
!
!   output argument list:
!     pall     - output nh field
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!$$$
  use m_kinds, only: r_kind,i_kind
  use gridmod, only: nlat,nlon
  use constants, only: zero
  use berror, only: wtaxs,wtxrs,inaxs,inxrs,bl2,mr,nr,nf,ndy,norm,nxem
  use smooth_polcarf, only: norsp,smooth_polcas,smooth_polcasa
  implicit none

! Declare passed variables
  real(r_kind),dimension(nlat,nlon),intent(in)  :: work
  real(r_kind),dimension(-nf:nf,-nf:nf),intent(inout)    :: pall

! Declare local variables
  real(r_kind),dimension(nlon+1,mr:nr)    :: p2all
  integer(i_kind) j,i,j1

! -----------------------------------------------------------------------------
  do j=mr,nr
     do i=1,nlon+1
        p2all(i,j)=zero
     end do
  end do
! North pole patch(p2) -- blending and transfer to grid

  do i=1,nlon
!    Load field into patches
     do j=mr,nr
        p2all(i,j)=work(nlat-j,i)
     enddo
  enddo
! Apply blending coefficients
  do j=ndy,nr
     j1=j-ndy+1
     do i=1,nlon
        p2all(i,j)=p2all(i,j)*bl2(j1)
     enddo
  enddo
! Interpolation to polar grid
  if(norsp>0) then
     call smooth_polcasa(pall,p2all)
  else
     call polcasa(pall,p2all,nxem,norm,nlon,wtaxs,wtxrs,inaxs,inxrs,nf,mr,nr)
  end if

  return
end subroutine grid2nh

subroutine grid2nh_ad(work,pall)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    grid2nh    perform adjoint of transformation from grid to nh patch
!   prgmmr: derber           org: np2                date: 2010-04-29
!
! abstract: grid2nh perform adjoint of transformation from grid to nh patch
!
! program history log:
!   2010-04-29  derber
!   input argument list:
!     pall     - input nh field
!
!   output argument list:
!     work     - horizontal field to be transformed
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!$$$
  use m_kinds, only: r_kind,i_kind
  use gridmod, only: nlat,nlon
  use constants, only: zero
  use berror, only: wtaxs,wtxrs,inaxs,inxrs,bl2,mr,nr,nf,ndy,norm,nxem
  use smooth_polcarf, only: norsp,smooth_polcas,smooth_polcasa
  implicit none

! Declare passed variables
  real(r_kind),dimension(nlat,nlon),intent(inout)  :: work
  real(r_kind),dimension(-nf:nf,-nf:nf),intent(inout)    :: pall

! Declare local variables
  real(r_kind),dimension(nlon+1,mr:nr)     :: p2all
  integer(i_kind) j,i,j1

! -----------------------------------------------------------------------------

! Adjoint of interpolation to polar grid
  if(norsp>0) then
     call smooth_polcas(pall,p2all)
  else
     call polcas(pall,p2all,nxem,norm,nlon,wtaxs,wtxrs,inaxs,inxrs,nf,mr,nr)
  end if
! North pole patch(p2) -- adjoint of blending and transfer to grid

! Apply blending coefficients
  do j=ndy,nr
     j1=j-ndy+1
     do i=1,nlon
        p2all(i,j)=p2all(i,j)*bl2(j1)
     enddo
  enddo

  do i=1,nlon
!    Load field into patches
     do j=mr,nr
        work(nlat-j,i)=work(nlat-j,i)+p2all(i,j)
     enddo
  enddo

  return
end subroutine grid2nh_ad

subroutine grid2sh(work,pall)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    grid2sh    perform transformation from grid to sh patch
!   prgmmr: derber           org: np2                date: 2010-04-29
!
! abstract: grid2sh perform transformation from grid to sh patch
!
! program history log:
!   2010-04-29  derber
!   input argument list:
!     work     - horizontal field to be transformed
!
!   output argument list:
!     pall     - output sh field
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!$$$
  use m_kinds, only: r_kind,i_kind
  use gridmod, only: nlat,nlon
  use constants, only: zero
  use berror, only: wtaxs,wtxrs,inaxs,inxrs,bl2,mr,nr,nf,ndy,norm,nxem
  use smooth_polcarf, only: norsp,smooth_polcasa
  implicit none

! Declare passed variables
  real(r_kind),dimension(nlat,nlon),intent(in)  :: work
  real(r_kind),dimension(-nf:nf,-nf:nf),intent(inout)    :: pall

! Declare local variables
  real(r_kind),dimension(nlon+1,mr:nr)    :: p3all
  integer(i_kind) j,i,j1

! -----------------------------------------------------------------------------

  do j=mr,nr
     do i=1,nlon+1
        p3all(i,j)=zero
     end do
  end do
! south pole patch(p3) -- blending and transfer to grid

  do i=1,nlon
!    Load field into patches
     do j=mr,nr
        p3all(i,j)=work(j+1,i)
     enddo
  enddo
! Apply blending coefficients
  do j=ndy,nr
     j1=j-ndy+1
     do i=1,nlon
        p3all(i,j)=p3all(i,j)*bl2(j1)
     enddo
  enddo
! Interpolate to polar grid
  if(norsp>0) then
     call smooth_polcasa(pall,p3all)
  else
     call polcasa(pall,p3all,nxem,norm,nlon,wtaxs,wtxrs,inaxs,inxrs,nf,mr,nr)
  end if

  return
end subroutine grid2sh

subroutine grid2sh_ad(work,pall)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    grid2sh    perform adjoint of transformation from grid to sh patch
!   prgmmr: derber           org: np2                date: 2010-04-29
!
! abstract: grid2sh perform adjoint of transformation from grid to sh patch
!
! program history log:
!   2010-04-29  derber
!   input argument list:
!     pall     - input sh field
!
!   output argument list:
!     work     - horizontal field to be transformed
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!$$$
  use m_kinds, only: r_kind,i_kind
  use gridmod, only: nlat,nlon
  use constants, only: zero
  use berror, only: wtaxs,wtxrs,inaxs,inxrs,bl2,mr,nr,nf,ndy,norm,nxem
  use smooth_polcarf, only: norsp,smooth_polcas
  implicit none

! Declare passed variables
  real(r_kind),dimension(nlat,nlon),intent(inout)        :: work
  real(r_kind),dimension(-nf:nf,-nf:nf),intent(inout)    :: pall

! Declare local variables
  real(r_kind),dimension(nlon+1,mr:nr)     :: p3all
  integer(i_kind) j,i,j1


! Interpolate to polar grid
  if(norsp>0) then
     call smooth_polcas(pall,p3all)
  else
     call polcas(pall,p3all,nxem,norm,nlon,wtaxs,wtxrs,inaxs,inxrs,nf,mr,nr)
  end if

! South pole patch(p2) -- adjoint of blending and transfer to grid

! Apply blending coefficients
  do j=ndy,nr
     j1=j-ndy+1
     do i=1,nlon
        p3all(i,j)=p3all(i,j)*bl2(j1)
     enddo
  enddo

  do i=1,nlon
!    Load field into patches
     do j=mr,nr
        work(j+1,i)=work(j+1,i)+p3all(i,j)
     enddo
  enddo

  return
end subroutine grid2sh_ad


subroutine rfxyyx(p1,nx,ny,iix,jjx,dssx,totwgt)
  
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    rfxyyx      perform horizontal smoothing
!   prgmmr: wu               org: np22                date: 2000-03-15
!
! abstract: smoothrf perform self-adjoint horizontal smoothing. nsloop
!           smoothing fields.
!
! program history log:
!   2000-03-15  wu
!   2004-08-24  derber - change indexing add rfhyt to speed things up
!
!   input argument list:
!     p1       - horizontal field to be smoothed
!     nx       - first dimension of p1
!     ny       - second dimension of p1
!     iix      - array of pointers for smoothing table (first dimension)
!     jjx      - array of pointers for smoothing table (second dimension)
!     dssx     - renormalization constants including variance
!     wgt      - weight (empirical*expected)
!
!   output argument list:
!                 all after horizontal smoothing
!     p1       - horizontal field which has been smoothed
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!$$$
  use m_kinds, only: r_kind,i_kind
  use constants, only:  zero
  use berror, only: be,table,ndeg,nhscrf
  implicit none

! Declare passed variables
  integer(i_kind)                        ,intent(in   ) :: nx,ny
  integer(i_kind),dimension(nx,ny,nhscrf),intent(in   ) :: iix,jjx
  real(r_kind),dimension(nx,ny)          ,intent(inout) :: p1
  real(r_kind),dimension(nx,ny)          ,intent(in   ) :: dssx
  real(r_kind),dimension(nhscrf)         ,intent(in   ) :: totwgt

! Declare local variables
  integer(i_kind) ix,iy,i,j,im,n

  real(r_kind),dimension(nx,ny):: p2,p1t,p1in
  real(r_kind),dimension(nx,ny,ndeg):: alx,aly

! Zero local arrays
  do iy=1,ny
     do ix=1,nx
        p1in(ix,iy)=p1(ix,iy)
        p1(ix,iy)=zero
     enddo
  enddo

! Loop over number of scales
 
  do n=1,nhscrf

     do iy=1,ny
        do ix=1,nx
           p2(ix,iy)=zero
        enddo
     enddo
     do im=1,ndeg
        do j=1,ny
           do i=1,nx
              alx(i,j,im)=table(iix(i,j,n),im)
              aly(i,j,im)=table(jjx(i,j,n),im)
           enddo
        enddo
     enddo

     call rfhx0(p1in,p2,nx,ny,ndeg,alx,be)

     call rfhyt(p2,p1t,nx,ny,ndeg,aly,be)

     do iy=1,ny
        do ix=1,nx
           p1t(ix,iy)=p1t(ix,iy)*dssx(ix,iy)*totwgt(n)
        enddo
     enddo

     call rfhy(p1t,p2,nx,ny,ndeg,aly,be)

     call rfhx0(p2,p1,nx,ny,ndeg,alx,be)

! end loop over number of horizontal scales
  end do

  return
end subroutine rfxyyx
! -----------------------------------------------------------------------------
subroutine rfhx0(p1,p2,nx,ny,ndeg,alx,be)

!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:   rfhx0        performs x component of recursive filter
!   prgmmr: wu               org: np22                date: 2000-03-15
!
! abstract: performs x component of recursive filter
!
! program history log:
!   2000-03-15  wu
!   2004-05-06  derber  combine regional, add multiple layers
!   2004-08-24  derber change indexing to 1-nx,1-ny
!
!   input argument list:
!     p1       - field to be smoothed
!     nx       - first dimension of p1
!     ny       - second dimension of p1
!     ndeg     - degree of smoothing   
!     alx      - smoothing coefficients
!     be       - smoothing coefficients
!
!   output argument list:
!     p2       - field after smoothing
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!$$$
  use m_kinds, only: r_kind,i_kind
  use constants, only:  zero
  implicit none

  integer(i_kind)                   ,intent(in   ) :: nx,ny,ndeg
  real(r_kind),dimension(nx,ny)     ,intent(in   ) :: p1
  real(r_kind),dimension(ndeg)      ,intent(in   ) :: be
  real(r_kind),dimension(nx,ny,ndeg),intent(in   ) :: alx
  real(r_kind),dimension(nx,ny)     ,intent(inout) :: p2

  integer(i_kind) ix,iy,kr,ki

  real(r_kind) gakr,gaki,dekr,deki,bekr,beki
  real(r_kind),dimension(ndeg,ny)   :: gap,dep

  do iy=1,ny
    do ix=1,ndeg
      gap(ix,iy)=zero
      dep(ix,iy)=zero
    end do
  end do

  if (mod(ndeg,2) == 1) then  

!    Advancing filter:
     do ix=1,nx
        do iy=1,ny
           gap(1,iy)=alx(ix,iy,1)*gap(1,iy)+be(1)*p1(ix,iy)
           p2(ix,iy)=p2(ix,iy)+gap(1,iy)
        enddo

                           ! treat remaining complex roots:
        do kr=2,ndeg,2  ! <-- index of "real" components
           ki=kr+1      ! <-- index of "imag" components
           bekr=be(kr)
           beki=be(ki)
           do iy=1,ny
              gakr=gap(kr,iy)
              gaki=gap(ki,iy)
              gap(kr,iy)=alx(ix,iy,kr)*gakr-alx(ix,iy,ki)*gaki+bekr*p1(ix,iy)
              gap(ki,iy)=alx(ix,iy,ki)*gakr+alx(ix,iy,kr)*gaki+beki*p1(ix,iy)
              p2(ix,iy)=p2(ix,iy)+gap(kr,iy)
           enddo
        enddo
     enddo

! Backing filter:
     do ix=nx,1,-1
!       treat real roots
        do iy=1,ny
           p2(ix,iy)=p2(ix,iy)+dep(1,iy)
           dep(1,iy)=alx(ix,iy,1)*(dep(1,iy)+be(1)*p1(ix,iy))
        enddo
                           ! treat remaining complex roots:
        do kr=2,ndeg,2   ! <-- index of "real" components
           ki=kr+1      ! <-- index of "imag" components
           do iy=1,ny
              p2(ix,iy)=p2(ix,iy)+dep(kr,iy)
              dekr=dep(kr,iy)+bekr*p1(ix,iy)
              deki=dep(ki,iy)+beki*p1(ix,iy)
              dep(kr,iy)=alx(ix,iy,kr)*dekr-alx(ix,iy,ki)*deki
              dep(ki,iy)=alx(ix,iy,ki)*dekr+alx(ix,iy,kr)*deki
           enddo
        enddo
     enddo

  else
     do iy=1,ny

        !       Advancing filter
        ! treat remaining complex roots:
        do kr=1,ndeg,2  ! <-- index of "real" components
           ki=kr+1      ! <-- index of "imag" components
           bekr=be(kr)
           beki=be(ki)
           do ix=1,nx
              gakr=gap(kr,iy)
              gaki=gap(ki,iy)
              gap(kr,iy)=alx(ix,iy,kr)*gakr-alx(ix,iy,ki)*gaki+bekr*p1(ix,iy)
              gap(ki,iy)=alx(ix,iy,ki)*gakr+alx(ix,iy,kr)*gaki+beki*p1(ix,iy)
              p2(ix,iy)=p2(ix,iy)+gap(kr,iy)
              
           end do
           
        !       Backing filter:
        ! treat remaining complex roots:
           do ix=nx,1,-1
              p2(ix,iy)=p2(ix,iy)+dep(kr,iy)
              dekr=dep(kr,iy)+bekr*p1(ix,iy)
              deki=dep(ki,iy)+beki*p1(ix,iy)
              dep(kr,iy)=alx(ix,iy,kr)*dekr-alx(ix,iy,ki)*deki
              dep(ki,iy)=alx(ix,iy,ki)*dekr+alx(ix,iy,kr)*deki
              
           enddo
        end do
     end do
  endif
  return
end subroutine rfhx0
! -----------------------------------------------------------------------------
subroutine rfhyt(p1,p2,nx,ny,ndegy,aly,be)

!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:   rfhyt        performs x component of recursive filter
!   prgmmr: wu               org: np22                date: 2000-03-15
!
! abstract: performs x component of recursive filter
!
! program history log:
!   2000-03-15  wu
!   2004-05-06  derber  combine regional, add multiple layers
!   2004-08-24  derber create rfhyt from rfhy - remove unnecessary computations
!                      remove unused parameters - change indexing
!
!   input argument list:
!     p1       - field to be smoothed
!     nx       - first dimension of p1
!     ny       - second dimension of p1
!     ndegy    - degree of smoothing y direction
!     aly      - smoothing coefficients y direction
!     be       - smoothing coefficients
!
!   output argument list:
!     p2       - field after smoothing
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!$$$

  use m_kinds, only: r_kind,i_kind
  use constants, only: zero
  implicit none

  integer(i_kind)                    ,intent(in   ) :: nx,ny,ndegy
  real(r_kind),dimension(nx,ny)      ,intent(in   ) :: p1
  real(r_kind),dimension(nx,ny,ndegy),intent(in   ) :: aly
  real(r_kind),dimension(ndegy)      ,intent(in   ) :: be
  real(r_kind),dimension(nx,ny)      ,intent(  out) :: p2

  integer(i_kind) ix,iy,kr,ki,ly

  real(r_kind),dimension(nx,ndegy):: gap,dep
  real(r_kind) gakr,gaki,dekr,deki
  real(r_kind) beki,bekr


  do ly=1,ndegy
     do ix=1,nx
        gap(ix,ly)=zero
        dep(ix,ly)=zero
     enddo
  enddo

  if (mod(ndegy,2) == 1) then

! Advancing filter:
     do iy=1,ny
!       treat the real root:
        do ix=1,nx
           gap(ix,1)=aly(ix,iy,1)*gap(ix,1)+be(1)*p1(ix,iy)
           p2(ix,iy)=gap(ix,1)
        enddo
                           ! treat remaining complex roots:
        do kr=2,ndegy,2  ! <-- index of "real" components
           ki=kr+1      ! <-- index of "imag" components
           bekr=be(kr)
           beki=be(ki)
           do ix=1,nx
              gakr=gap(ix,kr)
              gaki=gap(ix,ki)
              gap(ix,kr)=aly(ix,iy,kr)*gakr-aly(ix,iy,ki)*gaki+bekr*p1(ix,iy)
              gap(ix,ki)=aly(ix,iy,ki)*gakr+aly(ix,iy,kr)*gaki+beki*p1(ix,iy)
              p2(ix,iy)=p2(ix,iy)+gap(ix,kr)
           enddo
        enddo
     enddo

! Backing filter:
     do iy=ny,1,-1
!       treat the real root:
        do ix=1,nx
           p2(ix,iy)=p2(ix,iy)+dep(ix,1)
           dep(ix,1)=aly(ix,iy,1)*(dep(ix,1)+be(1)*p1(ix,iy))
        enddo
                           ! treat remaining complex roots:
        do kr=2,ndegy,2  ! <-- index of "real" components
           ki=kr+1      ! <-- index of "imag" components
           bekr=be(kr)
           beki=be(ki)
           do ix=1,nx
              p2(ix,iy)=p2(ix,iy)+dep(ix,kr)
              dekr=dep(ix,kr)+bekr*p1(ix,iy)
              deki=dep(ix,ki)+beki*p1(ix,iy)
              dep(ix,kr)=aly(ix,iy,kr)*dekr-aly(ix,iy,ki)*deki
              dep(ix,ki)=aly(ix,iy,ki)*dekr+aly(ix,iy,kr)*deki
           enddo
        enddo
     enddo

  else  

!    Advancing filter:
     do iy=1,ny
        do ix=1,nx
           p2(ix,iy)=zero
        enddo
        ! treat remaining complex roots:
        do kr=1,ndegy,2  ! <-- index of "real" components
           ki=kr+1      ! <-- index of "imag" components
           bekr=be(kr)
           beki=be(ki)
           do ix=1,nx
              gakr=gap(ix,kr)
              gaki=gap(ix,ki)
              gap(ix,kr)=aly(ix,iy,kr)*gakr-aly(ix,iy,ki)*gaki+bekr*p1(ix,iy)
              gap(ix,ki)=aly(ix,iy,ki)*gakr+aly(ix,iy,kr)*gaki+beki*p1(ix,iy)
              p2(ix,iy)=p2(ix,iy)+gap(ix,kr)
           enddo
        enddo
     enddo
     
!    Backing filter:
     do iy=ny,1,-1
        ! treat remaining complex roots:
        do kr=1,ndegy,2  ! <-- index of "real" components
           ki=kr+1      ! <-- index of "imag" components
           bekr=be(kr)
           beki=be(ki)
           do ix=1,nx
              p2(ix,iy)=p2(ix,iy)+dep(ix,kr)
              dekr=dep(ix,kr)+bekr*p1(ix,iy)
              deki=dep(ix,ki)+beki*p1(ix,iy)
              dep(ix,kr)=aly(ix,iy,kr)*dekr-aly(ix,iy,ki)*deki
              dep(ix,ki)=aly(ix,iy,ki)*dekr+aly(ix,iy,kr)*deki
           enddo
        enddo
     enddo
  endif
  return
end subroutine rfhyt
! -----------------------------------------------------------------------------
subroutine rfhy(p1,p2,nx,ny,ndegy,aly,be)

!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:   rfhy         performs x component of recursive filter
!   prgmmr: wu               org: np22                date: 2000-03-15
!
! abstract: performs x component of recursive filter
!
! program history log:
!   2000-03-15  wu
!   2004-05-06  derber  combine regional, add multiple layers
!   2004-08-24  derber  remove unused parameters and unnecessary computation
!                       change indexing
!
!   input argument list:
!     p1       - field to be smoothed
!     nx       - first dimension of p1
!     ny       - second dimension of p1
!     ndegy    - degree of smoothing y direction
!     aly      - smoothing coefficients y direction
!     be       - smoothing coefficients
!
!   output argument list:
!     p2       - field after smoothing
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!$$$

  use m_kinds, only: r_kind,i_kind
  use constants, only: zero
  implicit none

  integer(i_kind)                    ,intent(in   ) :: nx,ny,ndegy
  real(r_kind),dimension(nx,ny)      ,intent(in   ) :: p1
  real(r_kind),dimension(nx,ny,ndegy),intent(in   ) :: aly
  real(r_kind),dimension(ndegy)      ,intent(in   ) :: be
  real(r_kind),dimension(nx,ny)      ,intent(  out) :: p2

  integer(i_kind) ix,iy,kr,ki,ly

  real(r_kind) gakr,gaki,dekr,deki
  real(r_kind) beki,bekr

  real(r_kind),dimension(nx,ndegy):: gap,dep


  do ly=1,ndegy
     do ix=1,nx
        gap(ix,ly)=zero
        dep(ix,ly)=zero
     enddo
  end do

  if (mod(ndegy,2) == 1) then

! Advancing filter:
     do iy=1,ny
!       treat the real root:
        do ix=1,nx
           gap(ix,1)=aly(ix,iy,1)*gap(ix,1)+be(1)*p1(ix,iy)
           p2(ix,iy)=gap(ix,1)
        enddo
                           ! treat remaining complex roots:
        do kr=2,ndegy,2  ! <-- index of "real" components
           ki=kr+1      ! <-- index of "imag" components
           bekr=be(kr)
           beki=be(ki)
           do ix=1,nx
              gakr=gap(ix,kr)
              gaki=gap(ix,ki)
              gap(ix,kr)=aly(ix,iy,kr)*gakr-aly(ix,iy,ki)*gaki+bekr*p1(ix,iy)
              gap(ix,ki)=aly(ix,iy,ki)*gakr+aly(ix,iy,kr)*gaki+beki*p1(ix,iy)
              p2(ix,iy)=p2(ix,iy)+gap(ix,kr)
           enddo
        enddo
     enddo

! Backing filter:
     do iy=ny,1,-1
!       treat the real root:
        do ix=1,nx
           p2(ix,iy)=p2(ix,iy)+dep(ix,1)
           dep(ix,1)=aly(ix,iy,1)*(dep(ix,1)+be(1)*p1(ix,iy))
        enddo
                           ! treat remaining complex roots:
        do kr=2,ndegy,2  ! <-- index of "real" components
           ki=kr+1      ! <-- index of "imag" components
           bekr=be(kr)
           beki=be(ki)
           do ix=1,nx
              p2(ix,iy)=p2(ix,iy)+dep(ix,kr)
              dekr=dep(ix,kr)+bekr*p1(ix,iy)
              deki=dep(ix,ki)+beki*p1(ix,iy)
              dep(ix,kr)=aly(ix,iy,kr)*dekr-aly(ix,iy,ki)*deki
              dep(ix,ki)=aly(ix,iy,ki)*dekr+aly(ix,iy,kr)*deki
           enddo
        enddo
     enddo

  else  

!    Advancing filter:
     do iy=1,ny
        do ix=1,nx
           p2(ix,iy)=zero
        enddo
        ! treat remaining complex roots:
        do kr=1,ndegy,2  ! <-- index of "real" components
           ki=kr+1      ! <-- index of "imag" components
           bekr=be(kr)
           beki=be(ki)
           do ix=1,nx
              gakr=gap(ix,kr)
              gaki=gap(ix,ki)
              gap(ix,kr)=aly(ix,iy,kr)*gakr-aly(ix,iy,ki)*gaki+bekr*p1(ix,iy)
              gap(ix,ki)=aly(ix,iy,ki)*gakr+aly(ix,iy,kr)*gaki+beki*p1(ix,iy)
              p2(ix,iy)=p2(ix,iy)+gap(ix,kr)
           enddo
        enddo
     enddo
     
!    Backing filter:
     do iy=ny,1,-1
        ! treat remaining complex roots:
        do kr=1,ndegy,2  ! <-- index of "real" components
           ki=kr+1      ! <-- index of "imag" components
           bekr=be(kr)
           beki=be(ki)
           do ix=1,nx
              p2(ix,iy)=p2(ix,iy)+dep(ix,kr)
              dekr=dep(ix,kr)+bekr*p1(ix,iy)
              deki=dep(ix,ki)+beki*p1(ix,iy)
              dep(ix,kr)=aly(ix,iy,kr)*dekr-aly(ix,iy,ki)*deki
              dep(ix,ki)=aly(ix,iy,ki)*dekr+aly(ix,iy,kr)*deki
           enddo
        enddo
     enddo
  endif
  return
end subroutine rfhy
! ------------------------------------------------------------------------------
subroutine sqrt_smoothrf(z,work,nlevs)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    sqrt_smoothrf    perform sqrt horizontal part of background error
!   prgmmr: wu               org: np22                date: 2000-03-15
!
! abstract: smoothrf perform horizontal part of background error
!
! program history log:
!   2000-03-15  wu
!   2004-05-06  derber - combine regional, add multiple layers
!   2004-08-27  kleist - new berror variable
!   2004-10-26  wu - give smallest RF half weight for regional wind variables
!   2004-11-03  treadon - pass horizontal scale weighting factors through berror
!   2004-11-22  derber - add openMP
!   2005-03-09  wgu/kleist - square hzscl in totwgt calculation
!   2005-05-27  kleist/parrish - add option to use new patch interpolation
!                  if (norsp==0) will default to polar cascade
!   2005-11-16  wgu - set nmix=nr+1+(ny-nlat)/2 to make sure
!                  nmix+nrmxb=nr no matter what number nlat is.   
!   2010-05-22  todling - remove implicit ordering requirement in nvar_id
!
!   input argument list:
!     work     - horizontal fields to be smoothed
!     nlevs    - number of vertical levels for smoothing
!
!   output argument list:
!     work     - smoothed horizontal field
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!$$$
  use m_kinds, only: r_kind,i_kind
  use gridmod, only: nlat,nlon,nnnn1o
#ifdef USE_ALL_ORIGINAL
  use gridmod, only: regional
#endif /* USE_ALL_ORIGINAL */
  use jfunc,only: nval_lenz
  use constants, only: zero,half
  use berror, only: ii,jj,ii1,jj1,nhscrf,&
       ii2,jj2,slw,slw1,slw2,nx,ny,nf,hzscl,hswgt,nfg,nfnf
  use control_vectors, only:  nrf_var
  use m_mpimod, only:  nvar_id
  use smooth_polcarf, only: smooth_polcas
  implicit none

! Declare passed variables
  integer(i_kind)                        ,intent(in   ) :: nlevs
  real(r_kind),dimension(nval_lenz)      ,intent(in   ) :: z
  real(r_kind),dimension(nlat,nlon,nlevs),intent(inout) :: work

! Declare local variables
  integer(i_kind) j,i
  integer(i_kind) k,iz,kk,kkk

  real(r_kind),dimension(nhscrf):: totwgt
  real(r_kind),allocatable,dimension(:,:)::pall,zloc
  real(r_kind),dimension(nlat,nlon,3*nlevs) :: workout

#ifdef USE_ALL_ORIGINAL
! Regional case
  if(regional)then
!$omp parallel do  schedule(dynamic,1) private(k,i,j,iz,totwgt,zloc), &
!$omp  shared(nlevs,nhscrf,hswgt,hzscl,nrf_var,nvar_id,nlat,nlon,nnnn1o,slw,nx,ii,jj,z,work,ny),default(none)
     do k=1,nlevs

        allocate(zloc(nlat*nlon,nhscrf))
!       apply horizontal recursive filters
        do j=1,nhscrf
           totwgt(j)=sqrt(hswgt(j)*hzscl(j)*hzscl(j))
        end do
        
        if(nrf_var(nvar_id(k))=='sf'.or.nrf_var(nvar_id(k))=='vp')then
           totwgt(3)=sqrt(half)*totwgt(3)
        end if

        do j=1,nhscrf
           iz=nlat*nlon*(k-1)+nlat*nlon*nnnn1o*(j-1)
           do i=1,nlat*nlon
              zloc(i,j)=z(i+iz)
           end do
        end do
        
        call sqrt_rfxyyx(zloc,work(1,1,k),ny,nx,ii(1,1,1,k),&
             jj(1,1,1,k),slw(1,k),totwgt)
        
        deallocate(zloc)
     end do

! Global case
  else
#endif /* USE_ALL_ORIGINAL */

     do j=1,nhscrf
        totwgt(j)=sqrt(hswgt(j)*hzscl(j)*hzscl(j))
     end do
     
!       zero output array
     do k=1,nlevs
     end do
!$omp parallel do  schedule(dynamic,1) private(kk) &
!$omp private(i,j,k,iz,kkk,pall,zloc), &
!$omp   shared(nlevs,nlon,nlat,nhscrf,nfnf,nx,ny,nnnn1o,nfg,nf,z,ii,jj,ii1,jj1,ii2,jj2,slw2, &
!$omp          slw,slw1,workout,totwgt),default(none)
     do kk=1,3*nlevs

        k=(kk-1)/3+1
        kkk=mod(kk-1,3)+1

        do i=1,nlon
           do j=1,nlat
              workout(j,i,kk)=zero
           end do
        end do
!       Recursive filter applications

        if(kkk == 1)then

!          First do equatorial/mid-latitude band

           allocate(pall(ny,nx),zloc(ny*nx,nhscrf))
           do j=1,nhscrf
              iz=(ny*nx+2*nfnf)*(k-1+nnnn1o*(j-1))
              do i=1,ny*nx
                 zloc(i,j)=z(i+iz)
              end do
           end do
           call sqrt_rfxyyx(zloc,pall,ny,nx,ii(1,1,1,k),jj(1,1,1,k),slw(1,k),totwgt)
           call grid2tr_ad(workout(1,1,kk),pall)
           deallocate(pall,zloc)

        else if(kkk == 2)then

!          North pole patch --interpolate - recursive filter - adjoint interpolate

           allocate(pall(-nf:nf,-nf:nf),zloc(nfnf,nhscrf))
           do j=1,nhscrf
              iz=(ny*nx+2*nfnf)*(k-1+nnnn1o*(j-1))+ny*nx
              do i=1,nfnf
                 zloc(i,j)=z(i+iz)
              end do
           end do
           call sqrt_rfxyyx(zloc,pall,nfg,nfg,ii1(1,1,1,k),jj1(1,1,1,k),slw1(1,k),totwgt)
           call grid2nh_ad(workout(1,1,kk),pall)
           deallocate(pall,zloc)
        else if(kkk == 3)then

!          South pole patch --interpolate - recursive filter - adjoint interpolate

           allocate(pall(-nf:nf,-nf:nf),zloc(nfnf,nhscrf))
           do j=1,nhscrf
              iz=(ny*nx+2*nfnf)*(k-1+nnnn1o*(j-1))+ny*nx+nfnf
              do i=1,nfnf
                 zloc(i,j)=z(i+iz)
              end do
           end do
           call sqrt_rfxyyx(zloc,pall,nfg,nfg,ii2(1,1,1,k),jj2(1,1,1,k),slw2(1,k),totwgt)
           call grid2sh_ad(workout(1,1,kk),pall)
           deallocate(pall,zloc)
        end if
        
!    End of k loop over nlevs
     end do

!    Sum up three different patches  for each level
     do kk=1,nlevs
       kkk=(kk-1)*3
       do j=1,nlon
         do i=1,nlat
           work(i,j,kk)=workout(i,j,kkk+1) + workout(i,j,kkk+2) + &
                        workout(i,j,kkk+3)
         end do
       end do
     end do

#ifdef USE_ALL_ORIGINAL
! End of global block
  end if
#endif /* USE_ALL_ORIGINAL */

  return
end subroutine sqrt_smoothrf
! ------------------------------------------------------------------------------
subroutine sqrt_smoothrf_ad(z,work,nlevs)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    smoothrf    perform horizontal part of background error
!   prgmmr: wu               org: np22                date: 2000-03-15
!
! abstract: smoothrf perform horizontal part of background error
!
! program history log:
!   2000-03-15  wu
!   2004-05-06  derber - combine regional, add multiple layers
!   2004-08-27  kleist - new berror variable
!   2004-10-26  wu - give smallest RF half weight for regional wind variables
!   2004-11-03  treadon - pass horizontal scale weighting factors through berror
!   2004-11-22  derber - add openMP
!   2005-03-09  wgu/kleist - square hzscl in totwgt calculation
!   2005-05-27  kleist/parrish - add option to use new patch interpolation
!                   if (norsp==0) will default to polar cascade
!   2005-11-16  wgu - set nmix=nr+1+(ny-nlat)/2 to make sure
!                   nmix+nrmxb=nr no matter what number nlat is.   
!   2010-05-22  todling - remove implicit ordering requirement in nvar_id
!   2013-01-26  parrish - change work from intent(in) to intent(inout)
!
!   input argument list:
!     work     - horizontal fields to be smoothed
!     nlevs    - number of vertical levels for smoothing
!
!   output argument list:
!     z        - smoothed horizontal field
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!$$$
  use m_kinds, only: r_kind,i_kind
  use gridmod, only: nlat,nlon,nnnn1o
#ifdef USE_ALL_ORIGINAL
  use gridmod, only: regional
#endif /* USE_ALL_ORIGINAL */
  use jfunc,only: nval_lenz
  use constants, only: zero,half
  use berror, only: ii,jj,ii1,jj1,nhscrf,&
       ii2,jj2,slw,slw1,slw2,nx,ny,nf,hzscl,hswgt,nfg,nfnf
  use control_vectors, only:  nrf_var
  use m_mpimod, only:  nvar_id
  implicit none

! Declare passed variables
  integer(i_kind)                        ,intent(in   ) :: nlevs
  real(r_kind),dimension(nval_lenz)      ,intent(inout) :: z
  real(r_kind),dimension(nlat,nlon,nlevs),intent(inout) :: work

! Declare local variables
  integer(i_kind) j,i
  integer(i_kind) k,iz,kk,kkk

  real(r_kind),dimension(nhscrf):: totwgt
  real(r_kind),allocatable,dimension(:,:):: zloc,pall


#ifdef USE_ALL_ORIGINAL
! Regional case
  if(regional)then
!$omp parallel do  schedule(dynamic,1) private(k,i,j,iz,totwgt,zloc), &
!$omp  shared(nlevs,nhscrf,hswgt,hzscl,nrf_var,nvar_id,nlat,nlon,nnnn1o,slw,ii,jj,z,nx,ny,work),default(none)
     do k=1,nlevs

        allocate(zloc(nlat*nlon,nhscrf))
!       apply horizontal recursive filters
        do j=1,nhscrf
           totwgt(j)=sqrt(hswgt(j)*hzscl(j)*hzscl(j))
        end do

        if(nrf_var(nvar_id(k))=='sf'.or.nrf_var(nvar_id(k))=='vp')then
           totwgt(3)=sqrt(half)*totwgt(3)
        end if
		
        call sqrt_rfxyyx_ad(zloc,work(1,1,k),ny,nx,ii(1,1,1,k),&
             jj(1,1,1,k),slw(1,k),totwgt)

        do j=1,nhscrf
           iz=nlat*nlon*(k-1)+nlat*nlon*nnnn1o*(j-1)
           do i=1,nlat*nlon
              z(i+iz)=zloc(i,j)
           end do
        end do
        deallocate(zloc)
        
     end do

! Global case
  else
#endif /* USE_ALL_ORIGINAL */

     do j=1,nhscrf
        totwgt(j)=sqrt(hswgt(j)*hzscl(j)*hzscl(j))
     end do
     

!$omp parallel do  schedule(dynamic,1) private(kk) &
!$omp private(i,j,k,iz,kkk,pall,zloc), &
!$omp   shared(nlevs,nlon,nlat,nhscrf,nfnf,nx,ny,nnnn1o,z,ii,jj,ii1,jj1,slw,slw1, &
!$omp          ii2,jj2,slw2,nfg,nf,work,totwgt),default(none)
     do kk=1,3*nlevs

        k=(kk-1)/3+1
        kkk=mod(kk-1,3)+1

!       Recursive filter applications

        if(kkk == 1)then

!          First do equatorial/mid-latitude band
           allocate(pall(ny,nx),zloc(ny*nx,nhscrf))
           call grid2tr(work(1,1,k),pall)
           call sqrt_rfxyyx_ad(zloc,pall,ny,nx,ii(1,1,1,k),jj(1,1,1,k),slw(1,k),totwgt)
           do j=1,nhscrf
              iz=(ny*nx+2*nfnf)*(k-1+nnnn1o*(j-1))
              do i=1,ny*nx
                 z(i+iz)=z(i+iz)+zloc(i,j)
              end do
           end do
           deallocate(pall,zloc)

        else if(kkk == 2)then

!          North pole patch --interpolate - recursive filter - adjoint interpolate

           allocate(pall(-nf:nf,-nf:nf),zloc(nfnf,nhscrf))
           call grid2nh(work(1,1,k),pall)
           call sqrt_rfxyyx_ad(zloc,pall,nfg,nfg,ii1(1,1,1,k),jj1(1,1,1,k),slw1(1,k),totwgt)
           do j=1,nhscrf
              iz=(ny*nx+2*nfnf)*(k-1+nnnn1o*(j-1))+ny*nx
              do i=1,nfnf
                 z(i+iz)=z(i+iz)+zloc(i,j)
              end do
           end do
           deallocate(pall,zloc)

        else if(kkk == 3)then

!          South pole patch --interpolate - recursive filter - adjoint interpolate

           allocate(pall(-nf:nf,-nf:nf),zloc(nfnf,nhscrf))
           call grid2sh(work(1,1,k),pall)
           call sqrt_rfxyyx_ad(zloc,pall,nfg,nfg,ii2(1,1,1,k),jj2(1,1,1,k),slw2(1,k),totwgt)

           do j=1,nhscrf
              iz=(ny*nx+2*nfnf)*(k-1+nnnn1o*(j-1))+ny*nx+nfnf
              do i=1,nfnf
                 z(i+iz)=z(i+iz)+zloc(i,j)
              end do
           end do
           deallocate(pall,zloc)
        end if

!    End of k loop over nlevs
     end do

#ifdef USE_ALL_ORIGINAL
! End of global block
  end if
#endif /* USE_ALL_ORIGINAL */

  return
end subroutine sqrt_smoothrf_ad
! ------------------------------------------------------------------------------
subroutine sqrt_rfxyyx(z,p1,nx,ny,iix,jjx,dssx,totwgt)
  
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    sqrt_rfxyyx   sqrt perform horizontal smoothing
!   prgmmr: wu               org: np22                date: 2000-03-15
!
! abstract: smoothrf perform self-adjoint horizontal smoothing. nsloop
!           smoothing fields.
!
! program history log:
!   2000-03-15  wu
!   2004-08-24  derber - change indexing add rfhyt to speed things up
!
!   input argument list:
!     p1       - horizontal field to be smoothed
!     nx       - first dimension of p1
!     ny       - second dimension of p1
!     iix      - array of pointers for smoothing table (first dimension)
!     jjx      - array of pointers for smoothing table (second dimension)
!     dssx     - renormalization constants including variance
!     wgt      - weight (empirical*expected)
!
!   output argument list:
!                 all after horizontal smoothing
!     p1       - horizontal field which has been smoothed
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!$$$
  use m_kinds, only: r_kind,i_kind
  use constants, only:  zero
  use berror, only: be,table,ndeg,nhscrf
  implicit none

! Declare passed variables
  integer(i_kind)                     ,intent(in   ) :: nx,ny
  integer(i_kind),dimension(nx,ny,nhscrf),intent(in   ) :: iix,jjx
  real(r_kind)   ,dimension(nx,ny,3)  ,intent(in   ) :: z
  real(r_kind)   ,dimension(nx,ny)    ,intent(  out) :: p1
  real(r_kind)   ,dimension(nx,ny)    ,intent(in   ) :: dssx
  real(r_kind)   ,dimension(nhscrf)      ,intent(in   ) :: totwgt

! Declare local variables
  integer(i_kind) ix,iy,i,j,im,n

  real(r_kind),dimension(nx,ny):: p2,p1t
  real(r_kind),dimension(nx,ny,ndeg):: alx,aly

! Zero local arrays
  do iy=1,ny
     do ix=1,nx
        p1(ix,iy)=zero
     enddo
  enddo

! Loop over number of scales
 
  do n=1,nhscrf

     do im=1,ndeg
        do j=1,ny
           do i=1,nx
              alx(i,j,im)=table(iix(i,j,n),im)
              aly(i,j,im)=table(jjx(i,j,n),im)
           enddo
        enddo
     enddo

     do iy=1,ny
        do ix=1,nx
           p1t(ix,iy)=z(ix,iy,n)*sqrt(dssx(ix,iy))*totwgt(n)
        enddo
     enddo

     call rfhy(p1t,p2,nx,ny,ndeg,aly,be)

     call rfhx0(p2,p1,nx,ny,ndeg,alx,be)

! end loop over number of horizontal scales
  end do

  return
end subroutine sqrt_rfxyyx
! ------------------------------------------------------------------------------
subroutine sqrt_rfxyyx_ad(z,p1,nx,ny,iix,jjx,dssx,totwgt)
  
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    rfxyyx      perform horizontal smoothing
!   prgmmr: wu               org: np22                date: 2000-03-15
!
! abstract: smoothrf perform self-adjoint horizontal smoothing. nsloop
!           smoothing fields.
!
! program history log:
!   2000-03-15  wu
!   2004-08-24  derber - change indexing add rfhyt to speed things up
!
!   input argument list:
!     p1       - horizontal field to be smoothed
!     nx       - first dimension of p1
!     ny       - second dimension of p1
!     iix      - array of pointers for smoothing table (first dimension)
!     jjx      - array of pointers for smoothing table (second dimension)
!     dssx     - renormalization constants including variance
!     wgt      - weight (empirical*expected)
!
!   output argument list:
!                 all after horizontal smoothing
!     p1       - horizontal field which has been smoothed
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!$$$
  use m_kinds, only: r_kind,i_kind
  use constants, only:  zero
  use berror, only: be,table,ndeg,nhscrf
  implicit none

! Declare passed variables
  integer(i_kind)                     ,intent(in   ) :: nx,ny
  integer(i_kind),dimension(nx,ny,nhscrf),intent(in   ) :: iix,jjx
  real(r_kind)   ,dimension(nx,ny,3)  ,intent(  out) :: z
  real(r_kind)   ,dimension(nx,ny)    ,intent(inout) :: p1
  real(r_kind)   ,dimension(nx,ny)    ,intent(in   ) :: dssx
  real(r_kind)   ,dimension(nhscrf)      ,intent(in   ) :: totwgt

! Declare local variables
  integer(i_kind) ix,iy,i,j,im,n

  real(r_kind),dimension(nx,ny):: p2,p1t
  real(r_kind),dimension(nx,ny,ndeg):: alx,aly

! Loop over number of scales
 
  do n=1,nhscrf

     do iy=1,ny
        do ix=1,nx
           p2(ix,iy)=zero
        enddo
     enddo
     do im=1,ndeg
        do j=1,ny
           do i=1,nx
              alx(i,j,im)=table(iix(i,j,n),im)
              aly(i,j,im)=table(jjx(i,j,n),im)
           enddo
        enddo
     enddo

     call rfhx0(p1,p2,nx,ny,ndeg,alx,be)

     call rfhyt(p2,p1t,nx,ny,ndeg,aly,be)


     do iy=1,ny
        do ix=1,nx
           z(ix,iy,n)=p1t(ix,iy)*sqrt(dssx(ix,iy))*totwgt(n)
        enddo
     enddo

! end loop over number of horizontal scales
  end do

  return
end subroutine sqrt_rfxyyx_ad
! ------------------------------------------------------------------------------
