module general_sub2grid_mod
!$$$   module documentation block
!                .      .    .                                       .
! module:    general_sub2grid_mod  generalized sub2grid and grid2sub style routines
!   prgmmr: parrish          org: np22                date: 2010-02-05
!
! abstract: Generalized sub2grid and grid2sub routines with persistent
!           MPI_Alloc_mem + OpenMP NUMA first-touch workspaces, Two-Regime
!           Zero-LUT OpenMP pack/unpack, automatic node-interleaved slab
!           load-balancing (SlabSpread), hardware-agnostic MPI/OpenMP
!           placement auditing, and optional zero-copy persistent P2P/RMA/MPI-4
!           communication backends.
!$$$ end documentation block

   use, intrinsic :: iso_c_binding
   use omp_lib, only: omp_get_max_threads
   use m_kinds, only: r_double,i_kind,i_long,r_single,r_kind

   implicit none

! set default to private
   private
! set subroutines to public
   public :: general_sub2grid
   public :: general_grid2sub
   public :: general_gather2grid
   public :: general_scatter2sub
   public :: general_sub2grid_create_info
   public :: general_sub2grid_destroy_info
   public :: general_sube2suba
   public :: general_sube2suba_ad
   public :: general_suba2sube
   public :: general_sub2grid_init_comm
   public :: general_sub2grid_free_comm
   public :: general_sub2grid_audit_placement
   public :: general_sub2grid_has_mpi4
   public :: gsi_persist_alloc_bytes
   public :: gsi_persist_free_bytes
! set passed variables to public
   public :: sub2grid_info
   public :: general_deter_subdomain_withLayout ! TEMPORARY _RT

   integer(i_kind), parameter, public :: GSI_COMM_AUTO           = -1
   integer(i_kind), parameter, public :: GSI_COMM_ALLTOALLV      = 1
   integer(i_kind), parameter, public :: GSI_COMM_PERSIST_P2P    = 3
   integer(i_kind), parameter, public :: GSI_COMM_RMA_FENCE      = 4
   integer(i_kind), parameter, public :: GSI_COMM_RMA_HIER       = 5
   integer(i_kind), parameter, public :: GSI_COMM_RMA_LOCK       = 6
   integer(i_kind), parameter, public :: GSI_COMM_MPI4_PERSIST   = 7

   ! --- ISO_C_BINDING Interfaces to gsi_persist_comm.c ---
   interface
      function gsi_persist_has_mpi4_f() result(flag) bind(C, name="gsi_persist_has_mpi4_f")
         import :: c_int
         integer(c_int) :: flag
      end function gsi_persist_has_mpi4_f

      function gsi_env_slab_spread_f() result(flag) bind(C, name="gsi_env_slab_spread_f")
         import :: c_int
         integer(c_int) :: flag
      end function gsi_env_slab_spread_f

      function gsi_env_comm_mode_f() result(mode) bind(C, name="gsi_env_comm_mode_f")
         import :: c_int
         integer(c_int) :: mode
      end function gsi_env_comm_mode_f

      function gsi_persist_alloc_bytes(nbytes) result(ptr) bind(C, name="gsi_persist_alloc_bytes")
         import :: c_size_t, c_ptr
         integer(c_size_t), value :: nbytes
         type(c_ptr) :: ptr
      end function gsi_persist_alloc_bytes

      subroutine gsi_persist_free_bytes(ptr) bind(C, name="gsi_persist_free_bytes")
         import :: c_ptr
         type(c_ptr), value :: ptr
      end subroutine gsi_persist_free_bytes

      function gsi_persist_init_f(f_comm, mode, p2p_throttle, elem_bytes, &
                                  sendbuf, sendcounts, sdispls, &
                                  recvbuf, recvcounts, rdispls, handle_out) &
                                  result(ierr) bind(C, name="gsi_persist_init_f")
         import :: c_int, c_ptr
         integer(c_int), value :: f_comm, mode, p2p_throttle, elem_bytes
         type(c_ptr), value    :: sendbuf, recvbuf
         integer(c_int), intent(in) :: sendcounts(*), sdispls(*)
         integer(c_int), intent(in) :: recvcounts(*), rdispls(*)
         type(c_ptr), intent(out)   :: handle_out
         integer(c_int) :: ierr
      end function gsi_persist_init_f

      function gsi_persist_exec_f(handle_ptr) result(ierr) bind(C, name="gsi_persist_exec_f")
         import :: c_int, c_ptr
         type(c_ptr), value :: handle_ptr
         integer(c_int) :: ierr
      end function gsi_persist_exec_f

      subroutine gsi_persist_free_f(handle_ptr) bind(C, name="gsi_persist_free_f")
         import :: c_ptr
         type(c_ptr), intent(inout) :: handle_ptr
      end subroutine gsi_persist_free_f

      subroutine gsi_audit_placement_f(f_comm, auto_fix_threads, verbose, &
                                       local_ppn_out, pinning_ok_out, rec_mode_out) &
                                       bind(C, name="gsi_audit_placement_f")
         import :: c_int
         integer(c_int), value       :: f_comm, auto_fix_threads, verbose
         integer(c_int), intent(out) :: local_ppn_out, pinning_ok_out, rec_mode_out
      end subroutine gsi_audit_placement_f
   end interface

   interface general_sub2grid
     module procedure general_sub2grid_r_single_rank11
     module procedure general_sub2grid_r_single_rank14
     module procedure general_sub2grid_r_single_rank4
     module procedure general_sub2grid_r_double_rank11
     module procedure general_sub2grid_r_double_rank14
     module procedure general_sub2grid_r_double_rank4
   end interface

   interface general_grid2sub
     module procedure general_grid2sub_r_single_rank11
     module procedure general_grid2sub_r_single_rank41
     module procedure general_grid2sub_r_single_rank4
     module procedure general_grid2sub_r_double_rank11
     module procedure general_grid2sub_r_double_rank41
     module procedure general_grid2sub_r_double_rank4
   end interface

   interface general_gather2grid
     module procedure general_gather2grid_r_single_rank11
     module procedure general_gather2grid_r_single_rank13
     module procedure general_gather2grid_r_single_rank3
     module procedure general_gather2grid_r_double_rank11
     module procedure general_gather2grid_r_double_rank13
     module procedure general_gather2grid_r_double_rank3
   end interface

   interface general_scatter2sub
     module procedure general_scatter2sub_r_single_rank11
     module procedure general_scatter2sub_r_single_rank31
     module procedure general_scatter2sub_r_single_rank3
     module procedure general_scatter2sub_r_double_rank11
     module procedure general_scatter2sub_r_double_rank31
     module procedure general_scatter2sub_r_double_rank3
   end interface

   interface general_suba2sube
     module procedure general_suba2sube_r_single_rank1
     module procedure general_suba2sube_r_single_rank4
     module procedure general_suba2sube_r_double_rank1
     module procedure general_suba2sube_r_double_rank4
   end interface

   interface general_sube2suba
      module procedure general_sube2suba_r_single_rank1
      module procedure general_sube2suba_r_single_rank4
      module procedure general_sube2suba_r_double_rank1
      module procedure general_sube2suba_r_double_rank4
   end interface

   interface general_sube2suba_ad
      module procedure general_sube2suba_r_single_rank1_ad
      module procedure general_sube2suba_r_single_rank4_ad
      module procedure general_sube2suba_r_double_rank1_ad
      module procedure general_sube2suba_r_double_rank4_ad
   end interface

   ! Pointer-wrapped mutable workspace state so `type(sub2grid_info), intent(in) :: s`
   ! remains 100% compatible with all existing GSI callers (`general_sube2suba`, etc.)
   type s2g_ws_t
      integer :: mpi_type_r4 = 0
      integer :: mpi_type_r8 = 0

      type(c_ptr) :: c_sub_vars0_r4 = c_null_ptr
      type(c_ptr) :: c_sub_vars0_r8 = c_null_ptr
      type(c_ptr) :: c_work_r4      = c_null_ptr
      type(c_ptr) :: c_work_r8      = c_null_ptr
      type(c_ptr) :: c_g2s_recv_r4  = c_null_ptr
      type(c_ptr) :: c_g2s_recv_r8  = c_null_ptr

      type(c_ptr) :: bound_g2s_dst_r4 = c_null_ptr
      type(c_ptr) :: bound_g2s_dst_r8 = c_null_ptr

      real(r_single), pointer, contiguous :: sub_vars0_r4(:,:,:,:) => null()
      real(r_double), pointer, contiguous :: sub_vars0_r8(:,:,:,:) => null()
      real(r_single), pointer, contiguous :: work_r4(:,:)          => null()
      real(r_double), pointer, contiguous :: work_r8(:,:)          => null()
      real(r_single), pointer, contiguous :: g2s_recv_r4(:,:,:,:)  => null()
      real(r_double), pointer, contiguous :: g2s_recv_r8(:,:,:,:)  => null()

      integer(i_kind) :: comm_mode    = GSI_COMM_ALLTOALLV
      integer(i_kind) :: p2p_throttle = 16
      type(c_ptr)     :: req_s2g_r8   = c_null_ptr
      type(c_ptr)     :: req_g2s_r8   = c_null_ptr
      type(c_ptr)     :: req_s2g_r4   = c_null_ptr
      type(c_ptr)     :: req_g2s_r4   = c_null_ptr
   end type s2g_ws_t

   type sub2grid_info
      integer(i_kind):: inner_vars=0    ! number of inner-most loop variables
      integer(i_kind):: lat1=0          ! no. of lats on subdomain (no buffer)
      integer(i_kind):: lon1=0          ! no. of lons on subdomain (no buffer)
      integer(i_kind):: lat2=0          ! no. of lats on subdomain (buffer)
      integer(i_kind):: lon2=0          ! no. of lons on subdomain (buffer)
      integer(i_kind):: latlon11=0      ! no. of points on subdomain (including buffer)
      integer(i_kind):: latlon1n=0      ! latlon11*nsig
      integer(i_kind):: nlat=0          ! no. of latitudes
      integer(i_kind):: nlon=0          ! no. of longitudes
      integer(i_kind):: nsig=0          ! no. of vertical levels
      integer(i_kind):: num_fields=0    ! total number of fields/levels
      integer(i_kind):: iglobal=0       ! number of horizontal points on global grid
      integer(i_kind):: itotsub=0       ! number of horizontal points of all subdomains combined
      integer(i_kind):: kbegin_loc=0    ! starting slab index for local processor
      integer(i_kind):: kend_loc=0      ! ending slab index for local processor
      integer(i_kind):: kend_alloc=0    ! max(kend_loc,kbegin_loc)
      integer(i_kind):: nlevs_loc=0     ! number of active local levels ( = kend_loc-kbegin_loc+1)
      integer(i_kind):: nlevs_alloc=0   ! number of allocated local levels ( = kend_alloc-kbegin_loc+1)
      integer(i_kind):: npe=0           ! total number of processors
      integer(i_kind):: mype=-1         ! local processor
      integer(i_kind):: nskip=0         ! # of processors skipped between full horizontal fields in grid mode.
      logical:: periodic=.false.        ! logical flag for periodic e/w domains
      logical,pointer :: periodic_s(:) => null()
      logical,pointer :: vector(:)     => null()
      integer(i_kind),pointer :: ilat1(:)       => null()
      integer(i_kind),pointer :: jlon1(:)       => null()
      integer(i_kind),pointer :: istart(:)      => null()
      integer(i_kind),pointer :: jstart(:)      => null()
      integer(i_kind),pointer :: recvcounts(:)  => null()
      integer(i_kind),pointer :: displs_g(:)    => null()
      integer(i_kind),pointer :: rdispls(:)     => null()
      integer(i_kind),pointer :: sendcounts(:)  => null()
      integer(i_kind),pointer :: sdispls(:)     => null()
      integer(i_kind),pointer :: ijn(:)         => null()
      integer(i_kind),pointer :: ltosj(:)       => null()
      integer(i_kind),pointer :: ltosi(:)       => null()
      integer(i_kind),pointer :: recvcounts_s(:)=> null()
      integer(i_kind),pointer :: irc_s(:)       => null()
      integer(i_kind),pointer :: ird_s(:)       => null()
      integer(i_kind),pointer :: isc_g(:)       => null()
      integer(i_kind),pointer :: isd_g(:)       => null()
      integer(i_kind),pointer :: displs_s(:)    => null()
      integer(i_kind),pointer :: rdispls_s(:)   => null()
      integer(i_kind),pointer :: sendcounts_s(:)=> null()
      integer(i_kind),pointer :: sdispls_s(:)   => null()
      integer(i_kind),pointer :: ijn_s(:)       => null()
      integer(i_kind),pointer :: ltosj_s(:)     => null()
      integer(i_kind),pointer :: ltosi_s(:)     => null()
      integer(i_kind),pointer :: kbegin(:)      => null()
      integer(i_kind),pointer :: kend(:)        => null()
      integer(i_kind),pointer :: lnames(:,:)    => null()
      character(64),pointer   :: names(:,:)     => null()
      logical:: lallocated = .false.

      ! Compact O(NPE) peer workspace offsets + pointer-backed pinned workspace state
      integer(i_long), pointer :: peer_work_off_g(:) => null()
      integer(i_long), pointer :: peer_work_off_s(:) => null()
      type(s2g_ws_t),  pointer :: ws                 => null()
   end type sub2grid_info

   ! Module-cached node-interleaved rank map & placement audit state
   integer(i_kind), allocatable, save :: cached_spread_map_(:)
   integer(i_kind), save :: cached_spread_npe_  = -1
   integer(i_kind), save :: cached_spread_comm_ = -1

   logical, save         :: placement_checked_  = .false.
   logical, save         :: placement_healthy_  = .true.
   logical, save         :: layout_tip_printed_ = .false.
   integer(i_kind), save :: node_local_ppn_     = 1
   integer(i_kind), save :: recommended_mode_   = GSI_COMM_ALLTOALLV

   contains

   logical function general_sub2grid_has_mpi4()
      implicit none
      general_sub2grid_has_mpi4 = (gsi_persist_has_mpi4_f() /= 0_c_int)
   end function general_sub2grid_has_mpi4

   subroutine general_sub2grid_audit_placement(auto_fix, verbose, local_ppn, pinning_ok, rec_mode)
      use m_mpimod, only: gsi_mpi_comm_world
      implicit none
      logical, intent(in), optional          :: auto_fix, verbose
      integer(i_kind), intent(out), optional :: local_ppn, rec_mode
      logical, intent(out), optional         :: pinning_ok

      integer(c_int) :: c_fix, c_verb, c_ppn, c_ok, c_rec

      if (.not. placement_checked_) then
         c_fix  = 1_c_int
         c_verb = 1_c_int
         if (present(auto_fix)) c_fix  = merge(1_c_int, 0_c_int, auto_fix)
         if (present(verbose))  c_verb = merge(1_c_int, 0_c_int, verbose)

         call gsi_audit_placement_f(int(gsi_mpi_comm_world, c_int), c_fix, c_verb, &
                                    c_ppn, c_ok, c_rec)
         node_local_ppn_    = int(c_ppn, i_kind)
         placement_healthy_ = (c_ok /= 0_c_int)
         recommended_mode_  = int(c_rec, i_kind)
         placement_checked_ = .true.
      end if

      if (present(local_ppn))  local_ppn  = node_local_ppn_
      if (present(pinning_ok)) pinning_ok = placement_healthy_
      if (present(rec_mode))   rec_mode   = recommended_mode_
   end subroutine general_sub2grid_audit_placement

   subroutine ensure_spread_map_(comm, npe, mype_loc)
      use mpi, only: MPI_COMM_TYPE_SHARED, MPI_INFO_NULL, MPI_INTEGER
      implicit none
      integer, intent(in)         :: comm
      integer(i_kind), intent(in) :: npe, mype_loc
      integer :: node_comm, spread_comm, local_rank, ierr

      if (allocated(cached_spread_map_) .and. cached_spread_npe_ == npe .and. &
          cached_spread_comm_ == int(comm, i_kind)) return

      if (allocated(cached_spread_map_)) deallocate(cached_spread_map_)
      allocate(cached_spread_map_(0:npe-1))

      if (npe <= 1) then
         cached_spread_map_(0) = 0
      else
         call MPI_Comm_split_type(comm, MPI_COMM_TYPE_SHARED, int(mype_loc), &
                                  MPI_INFO_NULL, node_comm, ierr)
         call MPI_Comm_rank(node_comm, local_rank, ierr)
         call MPI_Comm_free(node_comm, ierr)

         call MPI_Comm_split(comm, 0, local_rank, spread_comm, ierr)
         call MPI_Allgather(int(mype_loc), 1, MPI_INTEGER, cached_spread_map_, &
                            1, MPI_INTEGER, spread_comm, ierr)
         call MPI_Comm_free(spread_comm, ierr)
      end if

      cached_spread_npe_  = npe
      cached_spread_comm_ = int(comm, i_kind)
   end subroutine ensure_spread_map_

   subroutine general_sub2grid_free_comm(s)
      implicit none
      type(sub2grid_info), intent(in) :: s

      if (.not. associated(s%ws)) return
      if (c_associated(s%ws%req_g2s_r8)) call gsi_persist_free_f(s%ws%req_g2s_r8)
      if (c_associated(s%ws%req_s2g_r8)) call gsi_persist_free_f(s%ws%req_s2g_r8)
      if (c_associated(s%ws%req_g2s_r4)) call gsi_persist_free_f(s%ws%req_g2s_r4)
      if (c_associated(s%ws%req_s2g_r4)) call gsi_persist_free_f(s%ws%req_s2g_r4)
      s%ws%bound_g2s_dst_r8 = c_null_ptr
      s%ws%bound_g2s_dst_r4 = c_null_ptr
      s%ws%comm_mode        = GSI_COMM_ALLTOALLV
   end subroutine general_sub2grid_free_comm

   subroutine free_pinned_workspaces_(s)
      implicit none
      type(sub2grid_info), intent(in) :: s

      if (.not. associated(s%ws)) return
      call general_sub2grid_free_comm(s)

      nullify(s%ws%sub_vars0_r4, s%ws%sub_vars0_r8)
      nullify(s%ws%work_r4,      s%ws%work_r8)
      nullify(s%ws%g2s_recv_r4,  s%ws%g2s_recv_r8)

      if (c_associated(s%ws%c_sub_vars0_r4)) then
         call gsi_persist_free_bytes(s%ws%c_sub_vars0_r4)
         s%ws%c_sub_vars0_r4 = c_null_ptr
      endif
      if (c_associated(s%ws%c_sub_vars0_r8)) then
         call gsi_persist_free_bytes(s%ws%c_sub_vars0_r8)
         s%ws%c_sub_vars0_r8 = c_null_ptr
      endif
      if (c_associated(s%ws%c_work_r4)) then
         call gsi_persist_free_bytes(s%ws%c_work_r4)
         s%ws%c_work_r4 = c_null_ptr
      endif
      if (c_associated(s%ws%c_work_r8)) then
         call gsi_persist_free_bytes(s%ws%c_work_r8)
         s%ws%c_work_r8 = c_null_ptr
      endif
      if (c_associated(s%ws%c_g2s_recv_r4)) then
         call gsi_persist_free_bytes(s%ws%c_g2s_recv_r4)
         s%ws%c_g2s_recv_r4 = c_null_ptr
      endif
      if (c_associated(s%ws%c_g2s_recv_r8)) then
         call gsi_persist_free_bytes(s%ws%c_g2s_recv_r8)
         s%ws%c_g2s_recv_r8 = c_null_ptr
      endif
   end subroutine free_pinned_workspaces_

   subroutine ensure_pinned_r8_(s, need_g2s_fallback)
      implicit none
      type(sub2grid_info), intent(in) :: s
      logical, intent(in), optional   :: need_g2s_fallback
      integer(c_size_t) :: n_sub0, n_work, n_g2sr
      integer(i_long)   :: idx_w, nw_cols
      integer(i_kind)   :: k, n1, n2, n3, n4
      logical :: alloc_g2s

      if (.not. associated(s%ws)) return
      alloc_g2s = .false.
      if (present(need_g2s_fallback)) alloc_g2s = need_g2s_fallback

      if (.not. c_associated(s%ws%c_sub_vars0_r8)) then
         n1 = max(1, s%inner_vars)
         n2 = max(1, s%lat1)
         n3 = max(1, s%lon1)
         n4 = max(1, s%num_fields)
         nw_cols = int(max(1, s%itotsub), i_long) * int(max(1, s%nlevs_alloc), i_long)

         n_sub0 = int(n1, c_size_t) * int(n2, c_size_t) * int(n3, c_size_t) * int(n4, c_size_t)
         n_work = int(n1, c_size_t) * int(nw_cols, c_size_t)

         s%ws%c_sub_vars0_r8 = gsi_persist_alloc_bytes(n_sub0 * 8_c_size_t)
         s%ws%c_work_r8      = gsi_persist_alloc_bytes(n_work * 8_c_size_t)

         call c_f_pointer(s%ws%c_sub_vars0_r8, s%ws%sub_vars0_r8, [n1, n2, n3, n4])
         call c_f_pointer(s%ws%c_work_r8,      s%ws%work_r8,      [int(n1, i_long), nw_cols])

         !$omp parallel do schedule(static) private(k)
         do k = 1, n4
            s%ws%sub_vars0_r8(:, :, :, k) = 0.0_r_double
         end do

         !$omp parallel do schedule(static) private(idx_w)
         do idx_w = 1_i_long, nw_cols
            s%ws%work_r8(:, idx_w) = 0.0_r_double
         end do
      endif

      if (alloc_g2s .and. .not. c_associated(s%ws%c_g2s_recv_r8)) then
         n1 = max(1, s%inner_vars)
         n2 = max(1, s%lat2)
         n3 = max(1, s%lon2)
         n4 = max(1, s%num_fields)
         n_g2sr = int(n1, c_size_t) * int(n2, c_size_t) * int(n3, c_size_t) * int(n4, c_size_t)

         s%ws%c_g2s_recv_r8 = gsi_persist_alloc_bytes(n_g2sr * 8_c_size_t)
         call c_f_pointer(s%ws%c_g2s_recv_r8, s%ws%g2s_recv_r8, [n1, n2, n3, n4])

         !$omp parallel do schedule(static) private(k)
         do k = 1, n4
            s%ws%g2s_recv_r8(:, :, :, k) = 0.0_r_double
         end do
      endif
   end subroutine ensure_pinned_r8_

   subroutine ensure_pinned_r4_(s, need_g2s_fallback)
      implicit none
      type(sub2grid_info), intent(in) :: s
      logical, intent(in), optional   :: need_g2s_fallback
      integer(c_size_t) :: n_sub0, n_work, n_g2sr
      integer(i_long)   :: idx_w, nw_cols
      integer(i_kind)   :: k, n1, n2, n3, n4
      logical :: alloc_g2s

      if (.not. associated(s%ws)) return
      alloc_g2s = .false.
      if (present(need_g2s_fallback)) alloc_g2s = need_g2s_fallback

      if (.not. c_associated(s%ws%c_sub_vars0_r4)) then
         n1 = max(1, s%inner_vars)
         n2 = max(1, s%lat1)
         n3 = max(1, s%lon1)
         n4 = max(1, s%num_fields)
         nw_cols = int(max(1, s%itotsub), i_long) * int(max(1, s%nlevs_alloc), i_long)

         n_sub0 = int(n1, c_size_t) * int(n2, c_size_t) * int(n3, c_size_t) * int(n4, c_size_t)
         n_work = int(n1, c_size_t) * int(nw_cols, c_size_t)

         s%ws%c_sub_vars0_r4 = gsi_persist_alloc_bytes(n_sub0 * 4_c_size_t)
         s%ws%c_work_r4      = gsi_persist_alloc_bytes(n_work * 4_c_size_t)

         call c_f_pointer(s%ws%c_sub_vars0_r4, s%ws%sub_vars0_r4, [n1, n2, n3, n4])
         call c_f_pointer(s%ws%c_work_r4,      s%ws%work_r4,      [int(n1, i_long), nw_cols])

         !$omp parallel do schedule(static) private(k)
         do k = 1, n4
            s%ws%sub_vars0_r4(:, :, :, k) = 0.0_r_single
         end do

         !$omp parallel do schedule(static) private(idx_w)
         do idx_w = 1_i_long, nw_cols
            s%ws%work_r4(:, idx_w) = 0.0_r_single
         end do
      endif

      if (alloc_g2s .and. .not. c_associated(s%ws%c_g2s_recv_r4)) then
         n1 = max(1, s%inner_vars)
         n2 = max(1, s%lat2)
         n3 = max(1, s%lon2)
         n4 = max(1, s%num_fields)
         n_g2sr = int(n1, c_size_t) * int(n2, c_size_t) * int(n3, c_size_t) * int(n4, c_size_t)

         s%ws%c_g2s_recv_r4 = gsi_persist_alloc_bytes(n_g2sr * 4_c_size_t)
         call c_f_pointer(s%ws%c_g2s_recv_r4, s%ws%g2s_recv_r4, [n1, n2, n3, n4])

         !$omp parallel do schedule(static) private(k)
         do k = 1, n4
            s%ws%g2s_recv_r4(:, :, :, k) = 0.0_r_single
         end do
      endif
   end subroutine ensure_pinned_r4_

   subroutine general_sub2grid_init_comm(s, mode, p2p_throttle, use_r8, use_r4, ext_g2s_r8, ext_g2s_r4)
      use m_mpimod, only: gsi_mpi_comm_world
      implicit none
      type(sub2grid_info), intent(in) :: s
      integer(i_kind), intent(in) :: mode
      integer(i_kind), intent(in), optional :: p2p_throttle
      logical, intent(in), optional :: use_r8, use_r4
      real(r_double), target, contiguous, intent(inout), optional :: ext_g2s_r8(:,:,:,:)
      real(r_single), target, contiguous, intent(inout), optional :: ext_g2s_r4(:,:,:,:)

      integer(i_kind) :: req_mode, eff_mode, env_mode
      integer(c_int)  :: c_comm, c_mode, c_throt, c_ebytes, rc
      logical :: do_r8, do_r4
      type(c_ptr) :: g2s_dst_ptr

      if (.not. associated(s%ws)) return
      call general_sub2grid_audit_placement()
      call general_sub2grid_free_comm(s)

      req_mode = mode
      env_mode = int(gsi_env_comm_mode_f(), i_kind)
      if (env_mode /= -99) req_mode = env_mode

      if (req_mode == GSI_COMM_AUTO) then
         if (recommended_mode_ == GSI_COMM_PERSIST_P2P .and. s%num_fields >= 3 * s%npe) then
            eff_mode = GSI_COMM_PERSIST_P2P
         else
            eff_mode = GSI_COMM_ALLTOALLV
         end if
      else if (req_mode == GSI_COMM_MPI4_PERSIST .and. .not. general_sub2grid_has_mpi4()) then
         eff_mode = GSI_COMM_ALLTOALLV
      else
         eff_mode = req_mode
      end if

      s%ws%comm_mode = eff_mode
      if (present(p2p_throttle)) s%ws%p2p_throttle = p2p_throttle

      do_r8 = .true.
      do_r4 = .false.
      if (present(use_r8)) do_r8 = use_r8
      if (present(use_r4)) do_r4 = use_r4

      if (eff_mode < GSI_COMM_PERSIST_P2P) then
         if (do_r8) call ensure_pinned_r8_(s, need_g2s_fallback=.false.)
         if (do_r4) call ensure_pinned_r4_(s, need_g2s_fallback=.false.)
         return
      endif

      c_comm  = int(gsi_mpi_comm_world, c_int)
      c_mode  = int(eff_mode, c_int)
      c_throt = int(s%ws%p2p_throttle, c_int)

      if (do_r8) then
         if (present(ext_g2s_r8)) then
            call ensure_pinned_r8_(s, need_g2s_fallback=.false.)
            g2s_dst_ptr           = c_loc(ext_g2s_r8(1,1,1,1))
            s%ws%bound_g2s_dst_r8 = g2s_dst_ptr
         else
            call ensure_pinned_r8_(s, need_g2s_fallback=.true.)
            g2s_dst_ptr           = s%ws%c_g2s_recv_r8
            s%ws%bound_g2s_dst_r8 = c_null_ptr
         endif

         c_ebytes = int(s%inner_vars * 8, c_int)
         rc = gsi_persist_init_f(c_comm, c_mode, c_throt, c_ebytes, &
                                 s%ws%c_sub_vars0_r8, s%recvcounts, s%rdispls, &
                                 s%ws%c_work_r8,      s%sendcounts, s%sdispls, &
                                 s%ws%req_s2g_r8)
         rc = gsi_persist_init_f(c_comm, c_mode, c_throt, c_ebytes, &
                                 s%ws%c_work_r8,      s%sendcounts_s, s%sdispls_s, &
                                 g2s_dst_ptr,         s%recvcounts_s, s%rdispls_s, &
                                 s%ws%req_g2s_r8)
      endif

      if (do_r4) then
         if (present(ext_g2s_r4)) then
            call ensure_pinned_r4_(s, need_g2s_fallback=.false.)
            g2s_dst_ptr           = c_loc(ext_g2s_r4(1,1,1,1))
            s%ws%bound_g2s_dst_r4 = g2s_dst_ptr
         else
            call ensure_pinned_r4_(s, need_g2s_fallback=.true.)
            g2s_dst_ptr           = s%ws%c_g2s_recv_r4
            s%ws%bound_g2s_dst_r4 = c_null_ptr
         endif

         c_ebytes = int(s%inner_vars * 4, c_int)
         rc = gsi_persist_init_f(c_comm, c_mode, c_throt, c_ebytes, &
                                 s%ws%c_sub_vars0_r4, s%recvcounts, s%rdispls, &
                                 s%ws%c_work_r4,      s%sendcounts, s%sdispls, &
                                 s%ws%req_s2g_r4)
         rc = gsi_persist_init_f(c_comm, c_mode, c_throt, c_ebytes, &
                                 s%ws%c_work_r4,      s%sendcounts_s, s%sdispls_s, &
                                 g2s_dst_ptr,         s%recvcounts_s, s%rdispls_s, &
                                 s%ws%req_g2s_r4)
      endif
   end subroutine general_sub2grid_init_comm

   subroutine build_peer_offsets_(s)
      implicit none
      type(sub2grid_info), intent(inout) :: s
      integer(i_kind) :: n

      if (associated(s%peer_work_off_g)) deallocate(s%peer_work_off_g)
      if (associated(s%peer_work_off_s)) deallocate(s%peer_work_off_s)
      allocate(s%peer_work_off_g(s%npe), s%peer_work_off_s(s%npe))

      s%peer_work_off_g(1) = 0_i_long
      s%peer_work_off_s(1) = 0_i_long
      do n = 2, s%npe
         s%peer_work_off_g(n) = s%peer_work_off_g(n-1) + int(s%ijn(n-1), i_long)   * int(s%nlevs_loc, i_long)
         s%peer_work_off_s(n) = s%peer_work_off_s(n-1) + int(s%ijn_s(n-1), i_long) * int(s%nlevs_loc, i_long)
      end do
   end subroutine build_peer_offsets_

   subroutine general_sub2grid_create_info(s,inner_vars,nlat,nlon,nsig,num_fields,regional, &
                                           vector,names,lnames,nskip,s_ref,verbose,enable_spread)
      use m_kinds, only: r_single
      use m_mpimod, only: gsi_mpi_comm_world, mpi_real4, mpi_real8, nxPE, nyPE
      implicit none

      type(sub2grid_info),     intent(inout) :: s
      integer(i_kind),         intent(in   ) :: inner_vars,nlat,nlon,nsig,num_fields
      logical,                 intent(in   ) :: regional
      logical,optional,        intent(in   ) :: vector(num_fields)
      character(64),optional,  intent(in   ) :: names(inner_vars,num_fields)
      integer(i_kind),optional,intent(in   ) :: lnames(inner_vars,num_fields)
      integer(i_kind),optional,intent(in   ) :: nskip
      type(sub2grid_info),optional,intent(inout) :: s_ref
      logical,        optional,intent(in   ) :: verbose
      logical,        optional,intent(in   ) :: enable_spread

      integer(i_kind) i,ierror,j,k,num_loc_groups,nextra,mm1,n,ns,npe_used,iadd,r
      integer(i_kind),allocatable :: idoit(:), orig_counts(:), spread_counts(:)
      logical :: verbose_, do_spread

      verbose_=.false.
      if(present(verbose)) verbose_=verbose

      do_spread = (gsi_env_slab_spread_f() /= 0_c_int)
      if (present(enable_spread)) do_spread = enable_spread

      call mpi_comm_size(gsi_mpi_comm_world,s%npe,ierror)
      call mpi_comm_rank(gsi_mpi_comm_world,s%mype,ierror)

      call general_sub2grid_audit_placement()

      s%inner_vars=inner_vars
      s%nlat=nlat
      s%nlon=nlon
      s%iglobal=nlat*nlon
      s%nsig=nsig
      s%num_fields=num_fields
      s%nskip=1
      if(present(nskip)) s%nskip=nskip
      if(s%lallocated) then
         if(present(s_ref)) then
            call general_sub2grid_destroy_info(s,s_ref)
         else
            call general_sub2grid_destroy_info(s)
         end if
      end if
      allocate(s%periodic_s(s%npe),s%jstart(s%npe),s%istart(s%npe),s%ilat1(s%npe),s%jlon1(s%npe))
      allocate(s%ijn(s%npe),s%ijn_s(s%npe))
      allocate(s%vector(num_fields))
      allocate(s%names(inner_vars,num_fields))
      allocate(s%lnames(inner_vars,num_fields))
      if(present(vector)) then
         s%vector=vector
      else
         s%vector=.false.
      end if
      if(present(names)) then
         s%names=names
      else
         s%names='X'
      end if
      if(present(lnames)) then
         s%lnames=lnames
      else
         s%lnames=0
      end if

!     first determine subdomains
      call general_deter_subdomain(s%npe,s%mype,s%nlat,s%nlon,regional, &
            s%periodic,s%periodic_s,s%lon1,s%lon2,s%lat1,s%lat2,s%ilat1,s%istart,s%jlon1,s%jstart,&
            verbose_)
      s%latlon11=s%lat2*s%lon2
      s%latlon1n=s%latlon11*s%nsig

      if (.not. layout_tip_printed_ .and. s%npe > 8 .and. nxPE > 0 .and. nyPE > 0) then
         layout_tip_printed_ = .true.
         if (s%mype == 0 .and. nxPE < nyPE .and. s%lat1 < 36) then
            write(6,'(" [GSI Layout Tip] Wide/short subdomain (lat1=",I0," x lon1=",I0," at layout ",I0,"x",I0, &
                     "). Swapping layout to ",I0,"x",I0," reduces halo volume & improves column-major locality.")') &
                  s%lat1, s%lon1, nxPE, nyPE, nyPE, nxPE
         end if
      end if

      allocate(s%isc_g(s%npe),s%isd_g(s%npe),s%displs_g(s%npe),s%displs_s(s%npe))
      allocate(s%ird_s(s%npe),s%irc_s(s%npe))

      s%ijn=s%ilat1*s%jlon1
      s%ijn_s=(s%ilat1+2)*(s%jlon1+2)
      mm1=s%mype+1
      do i=1,s%npe
         s%irc_s(i)=s%ijn_s(mm1)
         s%isc_g(i)=s%ijn(mm1)
      end do

!     obtain ltosi,ltosj
      if(present(s_ref)) then
         s%ltosi => s_ref%ltosi
         s%ltosj => s_ref%ltosj
      else
         allocate(s%ltosi(s%nlat*s%nlon),s%ltosj(s%nlat*s%nlon))
         s%ltosi=0
         s%ltosj=0
      end if

!     load arrays dealing with global grids
      s%isd_g(1)=0
      s%displs_g(1)=0
      do n=1,s%npe
         if(n/=1) then
            s%isd_g(n)=s%isd_g(n-1)+s%isc_g(n-1)
            s%displs_g(n)=s%displs_g(n-1)+s%ijn(n-1)
         end if
         if(.not.present(s_ref)) then
            do j=1,s%jlon1(n)
               ns=s%displs_g(n)+(j-1)*s%ilat1(n)
               do i=1,s%ilat1(n)
                  ns=ns+1
                  s%ltosi(ns)=s%istart(n)+i-1
                  s%ltosj(ns)=s%jstart(n)+j-1
               end do
            end do
         end if
      end do

!     Load arrays dealing with subdomain grids
      s%ird_s(1)=0
      s%displs_s(1)=0
      do n=1,s%npe
         if(n/=1) then
            s%ird_s(n)=s%ird_s(n-1)+s%irc_s(n-1)
            s%displs_s(n)=s%displs_s(n-1)+s%ijn_s(n-1)
         end if
      end do
      s%itotsub=s%displs_s(s%npe)+s%ijn_s(s%npe)

!     obtain ltosi_s,ltosj_s
      if(present(s_ref)) then
         s%ltosi_s => s_ref%ltosi_s
         s%ltosj_s => s_ref%ltosj_s
      else
         allocate(s%ltosi_s(s%itotsub),s%ltosj_s(s%itotsub))
         s%ltosi_s=0
         s%ltosj_s=0
      end if

      if(.not.present(s_ref)) then
         if(regional)then
            do n=1,s%npe
               do j=1,s%jlon1(n)+2
                  ns=s%displs_s(n)+(j-1)*(s%ilat1(n)+2)
                  do i=1,s%ilat1(n)+2
                     ns=ns+1
                     s%ltosi_s(ns)=s%istart(n)+i-2
                     s%ltosj_s(ns)=s%jstart(n)+j-2
                     if(s%ltosi_s(ns)==0) s%ltosi_s(ns)=1
                     if(s%ltosi_s(ns)==nlat+1) s%ltosi_s(ns)=s%nlat
                     if(s%ltosj_s(ns)==0) s%ltosj_s(ns)=1
                     if(s%ltosj_s(ns)==nlon+1) s%ltosj_s(ns)=s%nlon
                  end do
               end do
            end do
         else
            do n=1,s%npe
               do j=1,s%jlon1(n)+2
                  ns=s%displs_s(n)+(j-1)*(s%ilat1(n)+2)
                  do i=1,s%ilat1(n)+2
                     ns=ns+1
                     s%ltosi_s(ns)=s%istart(n)+i-2
                     s%ltosj_s(ns)=s%jstart(n)+j-2
                     if(s%ltosi_s(ns)==0) s%ltosi_s(ns)=1
                     if(s%ltosi_s(ns)==nlat+1) s%ltosi_s(ns)=nlat
                     if(s%ltosj_s(ns)==0) s%ltosj_s(ns)=nlon
                     if(s%ltosj_s(ns)==nlon+1) s%ltosj_s(ns)=1
                  end do
               end do
            end do
         endif
      endif

!     next, determine vertical layout:
      allocate(idoit(0:s%npe-1))
      if(.not.present(nskip).and.s%num_fields<s%npe) then
         call get_iuse_pe(s%npe,s%num_fields,idoit,verbose_)
         npe_used=s%num_fields
         if(s%mype==0.and.verbose_) &
           write(6,*)' npe,num_fields,npe_used,idoit=',s%npe,s%num_fields,npe_used,idoit
      else
         idoit=0
         npe_used=0
         do n=0,s%npe-1,s%nskip
            npe_used=npe_used+1
            idoit(n)=1
         end do
      end if
      allocate(s%kbegin(0:s%npe),s%kend(0:s%npe-1))
      if (npe_used/= 0) then
         num_loc_groups=s%num_fields/npe_used
      else
         num_loc_groups=0
      endif
      nextra=s%num_fields-num_loc_groups*npe_used
      s%kbegin(0)=1
      k=0
      iadd=1
      do n=1,s%npe
         k=k+idoit(n-1)
         if(k>nextra) iadd=0
         s%kbegin(n)=s%kbegin(n-1)+idoit(n-1)*(iadd+num_loc_groups)
      end do
      do k=0,s%npe-1
         s%kend(k)=s%kbegin(k+1)-1
      end do
      deallocate(idoit)

      ! Node-interleaved slab spreading when num_fields > npe has remainder slabs.
      ! Deterministic across all descriptors with matching (npe, num_fields), preserving
      ! 1-to-1 slab ownership between coupled dual-resolution descriptors (se, sa).
      if (do_spread .and. .not. present(nskip) .and. s%num_fields > s%npe .and. nextra > 0) then
         call ensure_spread_map_(gsi_mpi_comm_world, s%npe, s%mype)
         allocate(orig_counts(0:s%npe-1), spread_counts(0:s%npe-1))
         do r = 0, s%npe - 1
            orig_counts(r) = max(0, s%kend(r) - s%kbegin(r) + 1)
         end do
         do r = 0, s%npe - 1
            spread_counts(cached_spread_map_(r)) = orig_counts(r)
         end do
         s%kbegin(0) = 1
         do r = 0, s%npe - 1
            s%kend(r)     = s%kbegin(r) + spread_counts(r) - 1
            s%kbegin(r+1) = s%kend(r) + 1
         end do
         deallocate(orig_counts, spread_counts)
      end if

      if(s%mype == 0.and.verbose_) then
         do k=0,s%npe-1
            write(6,*)' in general_sub2grid_create_info, k,kbegin,kend,nlevs_loc,nlevs_alloc=', &
               k,s%kbegin(k),s%kend(k),s%kend(k)-s%kbegin(k)+1,max(s%kbegin(k),s%kend(k))-s%kbegin(k)+1
         end do
      end if

      s%kbegin_loc=s%kbegin(s%mype)
      s%kend_loc=s%kend(s%mype)
      s%kend_alloc=max(s%kend_loc,s%kbegin_loc)
      s%nlevs_loc=max(0, s%kend_loc-s%kbegin_loc+1)
      s%nlevs_alloc=max(1, s%kend_alloc-s%kbegin_loc+1)

!     get alltoallv indices for sub2grid
      allocate(s%sendcounts(0:s%npe-1),s%sdispls(0:s%npe))
      allocate(s%recvcounts(0:s%npe-1),s%rdispls(0:s%npe))
      s%sdispls(0)=0
      do k=0,s%npe-1
         s%sendcounts(k)=s%ijn(k+1)*s%nlevs_loc
         s%sdispls(k+1)=s%sdispls(k)+s%sendcounts(k)
      end do
      s%rdispls(0)=0
      do k=0,s%npe-1
         s%recvcounts(k)=s%ijn(s%mype+1)*max(0, s%kend(k)-s%kbegin(k)+1)
         s%rdispls(k+1)=s%rdispls(k)+s%recvcounts(k)
      end do

!     get alltoallv indices for grid2sub
      allocate(s%sendcounts_s(0:s%npe-1),s%sdispls_s(0:s%npe))
      allocate(s%recvcounts_s(0:s%npe-1),s%rdispls_s(0:s%npe))
      s%sdispls_s(0)=0
      do k=0,s%npe-1
         s%sendcounts_s(k)=s%ijn_s(k+1)*s%nlevs_loc
         s%sdispls_s(k+1)=s%sdispls_s(k)+s%sendcounts_s(k)
      end do
      s%rdispls_s(0)=0
      do k=0,s%npe-1
         s%recvcounts_s(k)=s%ijn_s(s%mype+1)*max(0, s%kend(k)-s%kbegin(k)+1)
         s%rdispls_s(k+1)=s%rdispls_s(k)+s%recvcounts_s(k)
      end do

      call build_peer_offsets_(s)

      allocate(s%ws)
      call mpi_type_contiguous(s%inner_vars, mpi_real4, s%ws%mpi_type_r4, ierror)
      call mpi_type_commit(s%ws%mpi_type_r4, ierror)
      call mpi_type_contiguous(s%inner_vars, mpi_real8, s%ws%mpi_type_r8, ierror)
      call mpi_type_commit(s%ws%mpi_type_r8, ierror)

      s%lallocated=.true.
   end subroutine general_sub2grid_create_info

   subroutine get_iuse_pe(npe,nz,iuse_pe,verbose)
      use constants, only: zero
      use m_mpimod, only: mype
      implicit none

      integer(i_kind),intent(in) ::npe,nz
      integer(i_kind),intent(out)::iuse_pe(0:npe-1)
      logical,        intent(in) :: verbose

      integer(i_kind) i,icount,nskip,ipoint
      real(r_kind) :: point,skip2

      iuse_pe=1
      if(npe <= nz) then
         if(mype == 0 .and. verbose) &
            write(6,*)' nz,npe=',nz,npe,' ---- no iskip found, all processors used'
      else
         nskip=npe-nz
         if(nskip > 0)then
            skip2=float(npe)/float(nskip)
            point=zero
            do i=1,nskip
               ipoint=min(max(0,nint(point)),npe-1)
               iuse_pe(ipoint)=0
               point=point+skip2
            end do
         end if
         icount=0
         do i=0,npe-1
            if(iuse_pe(i) > 0)icount = icount+1
         end do
         if(icount /= nz) then
            write(6,*)' get_pe2 - inconsistent icount,nz ',nz,icount,'program stops',npe,skip2
            call stop2(999)
         end if
         if(mype == 0 .and. verbose)write(6,*) ' in get_pe2 ',nz,icount,npe,skip2
      end if
   end subroutine get_iuse_pe

   subroutine general_sub2grid_destroy_info(s,s_ref)
      implicit none

      type(sub2grid_info),         intent(inout) :: s
      type(sub2grid_info),optional,intent(inout) :: s_ref
      integer :: ierr

      if(s%lallocated) then
         if (associated(s%ws)) then
            call free_pinned_workspaces_(s)
            if (s%ws%mpi_type_r4 /= 0) then
               call mpi_type_free(s%ws%mpi_type_r4, ierr)
               s%ws%mpi_type_r4 = 0
            endif
            if (s%ws%mpi_type_r8 /= 0) then
               call mpi_type_free(s%ws%mpi_type_r8, ierr)
               s%ws%mpi_type_r8 = 0
            endif
            deallocate(s%ws)
            nullify(s%ws)
         endif

         if (associated(s%peer_work_off_g)) deallocate(s%peer_work_off_g)
         if (associated(s%peer_work_off_s)) deallocate(s%peer_work_off_s)

         deallocate(s%periodic_s,s%vector,s%ilat1,s%jlon1,s%istart,s%jstart,s%recvcounts,s%displs_g)
         deallocate(s%rdispls,s%sendcounts,s%sdispls,s%ijn,s%recvcounts_s)
         deallocate(s%irc_s,s%ird_s,s%isc_g,s%isd_g,s%displs_s,s%rdispls_s,s%sendcounts_s,s%sdispls_s)
         deallocate(s%ijn_s,s%kbegin,s%kend,s%lnames,s%names)
         if(present(s_ref)) then
            s%ltosj   => NULL()
            s%ltosi   => NULL()
            s%ltosj_s => NULL()
            s%ltosi_s => NULL()
            if(associated(s_ref%ltosj_s)) deallocate(s_ref%ltosj_s)
            if(associated(s_ref%ltosi_s)) deallocate(s_ref%ltosi_s)
            if(associated(s_ref%ltosj))   deallocate(s_ref%ltosj)
            if(associated(s_ref%ltosi))   deallocate(s_ref%ltosi)
         else
            if(associated(s%ltosj_s)) deallocate(s%ltosj_s)
            if(associated(s%ltosi_s)) deallocate(s%ltosi_s)
            if(associated(s%ltosj))   deallocate(s%ltosj)
            if(associated(s%ltosi))   deallocate(s%ltosi)
         end if
         s%lallocated=.false.
      end if
   end subroutine general_sub2grid_destroy_info

   subroutine general_deter_subdomain(npe,mype,nlat,nlon,regional, &
                    periodic,periodic_s,lon1,lon2,lat1,lat2,ilat1,istart,jlon1,jstart,&
                    verbose)
      use m_kinds, only: i_kind
      use m_mpimod, only: nxPE, nyPE
      use mpeu_util, only: die
      implicit none

      integer(i_kind),intent(in   ) :: npe,mype,nlat,nlon
      logical        ,intent(in   ) :: regional
      logical        ,intent(  out) :: periodic,periodic_s(npe)
      integer(i_kind),intent(  out) :: lon1,lon2,lat1,lat2
      integer(i_kind),intent(  out) :: ilat1(npe),istart(npe),jlon1(npe),jstart(npe)
      logical        ,intent(in   ) :: verbose

      character(len=*), parameter :: myname_='general_deter_subdomain'

      if ( nxPE > 0 .AND. nyPE > 0 ) then
         if( npe/=nxpe*nype ) then
             call die(myname_,'NPE inconsistent from  NxPE NyPE ',npe)
         endif
         call general_deter_subdomain_withLayout(npe,nxPE,nyPE,mype,nlat,nlon,regional, &
                        periodic,periodic_s,lon1,lon2,lat1,lat2,ilat1,istart,jlon1,jstart,verbose)
      else
         call general_deter_subdomain_nolayout(npe,mype,nlat,nlon,regional, &
                        periodic,periodic_s,lon1,lon2,lat1,lat2,ilat1,istart,jlon1,jstart,verbose)
      endif
   end subroutine general_deter_subdomain

   subroutine general_deter_subdomain_withLayout(npe,nxpe,nype,mype,nlat,nlon,regional, &
                    periodic,periodic_s,lon1,lon2,lat1,lat2,ilat1,istart,jlon1,jstart, &
                    verbose)
      use m_kinds, only: i_kind
      implicit none

      integer(i_kind),intent(in   ) :: mype,nxpe,nype
      integer(i_kind),intent(in   ) :: npe,nlat,nlon
      logical        ,intent(in   ) :: regional
      logical        ,intent(  out) :: periodic,periodic_s(npe)
      integer(i_kind),intent(  out) :: lon1,lon2,lat1,lat2
      integer(i_kind),intent(  out) :: ilat1(npe),istart(npe),jlon1(npe),jstart(npe)
      logical,        intent(in   ) :: verbose

      integer(i_kind) :: i,j,k,istart0, jstart0
      integer(i_kind) :: imxy(nxpe), jmxy(nype)
      integer(i_kind) :: im,jm,mm1

      periodic=.false.
      periodic_s=.false.
      im=nlon; jm=nlat

      call get_local_dims_ ( im,imxy,nxpe )
      call get_local_dims_ ( jm,jmxy,nype )

      K=0
      jstart0 = 1
      do j=1,nype
         istart0 = 1
         if (j>1) then
            jstart0 = jstart0 + jmxy(J-1)
         end if
         do i=1,nxpe
            k = k + 1
            ilat1(k) = jmxy(j)
            istart(k) = jstart0
            jlon1(k) = imxy(i)
            if (i>1) then
               istart0 = istart0 + imxy(i-1)
            end if
            jstart(k) = istart0

            if (jlon1(k)==nlon.and..not.regional) then
               periodic=.true.
               periodic_s(k)=.true.
            endif
         END DO
      END DO

      mm1=mype+1
      lat1=ilat1(mm1)
      lon1=jlon1(mm1)
      lat2=lat1+2
      lon2=lon1+2

      if ( verbose ) then
         do k=1,nxpe*nype
            write(6,100) k,istart(k),jstart(k),ilat1(k),jlon1(k),lat1*lon1
         end do
      end if
100   format('general_DETER_SUBDOMAIN_withlayout:  task,istart,jstart,ilat1,jlon1=',6(i6,1x))
   end subroutine general_deter_subdomain_withLayout

   subroutine get_local_dims_ ( dim_world,dim,ndes )
      implicit none
      integer(i_kind),intent(in   ) :: dim_world, ndes
      integer(i_kind),intent(inout) :: dim(0:ndes-1)
      integer(i_kind) n,im,rm

      im = dim_world/ndes
      rm = dim_world-ndes*im
      do n=0,ndes-1
         dim(n) = im
         if( n<=rm-1 ) dim(n) = im+1
      enddo
   end subroutine get_local_dims_

   subroutine general_deter_subdomain_nolayout(npe,mype,nlat,nlon,regional, &
                    periodic,periodic_s,lon1,lon2,lat1,lat2,ilat1,istart,jlon1,jstart,&
                    verbose)
      implicit none

      integer(i_kind),intent(in   ) :: npe,mype,nlat,nlon
      logical        ,intent(in   ) :: regional
      logical        ,intent(  out) :: periodic,periodic_s(npe)
      integer(i_kind),intent(  out) :: lon1,lon2,lat1,lat2
      integer(i_kind),intent(  out) :: ilat1(npe),istart(npe),jlon1(npe),jstart(npe)
      logical,        intent(in   ) :: verbose

      integer(i_kind) npts,nrnc,iinum,iileft,jrows,jleft,k,i,jjnum
      integer(i_kind) j,mm1,iicnt,ipts,jjleft
      integer(i_kind),dimension(npe+1):: iiend,jjend,iistart
      real(r_kind):: anperpe

      periodic=.false.
      periodic_s=.false.
      npts=nlat*nlon
      anperpe=float(npts)/float(npe)

      nrnc=sqrt(anperpe)
      iinum=nlon/nrnc
      if(iinum==0) iinum=1
      iicnt=nlon/iinum
      iileft=nlon-iicnt*iinum
      jrows=npe/iinum
      jleft=npe-jrows*iinum

      k=0
      istart=1
      jstart=1
      iistart(1)=1
      do i=1,iinum
         ipts = iicnt
         if(i <= iileft)ipts=ipts+1
         iiend(i)=iistart(i)+ipts-1
         iistart(i+1)=iiend(i)+1
         jjnum=jrows
         if(i <= jleft)jjnum=jrows+1
         do j=1,jjnum
            k=k+1
            jlon1(k)=ipts
            jstart(k)= iistart(i)
            ilat1(k)=nlat/jjnum
            jjleft=nlat-ilat1(k)*jjnum
            if(j <= jjleft)ilat1(k)=ilat1(k)+1
            if(j > 1)istart(k)=jjend(j-1)+1
            jjend(j)=istart(k)+ilat1(k)-1

            if (jlon1(k)==nlon.and..not.regional) then
               periodic=.true.
               periodic_s(k)=.true.
            endif
            if(mype == 0 .and. verbose) &
                 write(6,100) k-1,istart(k),jstart(k),ilat1(k),jlon1(k)
         end do
      end do
100   format('general_DETER_SUBDOMAIN_nolayout:  task,istart,jstart,ilat1,jlon1=',6(i6,1x))

      mm1=mype+1
      lat1=ilat1(mm1)
      lon1=jlon1(mm1)
      lat2=lat1+2
      lon2=lon1+2
   end subroutine general_deter_subdomain_nolayout

   ! =========================================================================
   ! OPTIMIZED SINGLE-PRECISION SUB2GRID / GRID2SUB
   ! =========================================================================

   subroutine general_sub2grid_r_single_rank11(s,sub_vars,grid_vars)
      use m_rerank, only: rerank
      implicit none

      type(sub2grid_info),intent(in   ) :: s
      real(r_single),     intent(in   ) :: sub_vars(:)
      real(r_single),     intent(inout) :: grid_vars(:)

      real(r_single),pointer,dimension(:,:,:,:) :: sub_vars_r4=>NULL()
      real(r_single),pointer,dimension(:,:,:,:) :: grid_vars_r4=>NULL()
      integer(i_kind) mold4(2,2,2,2)

      sub_vars_r4  => rerank(sub_vars ,mold4,(/s%inner_vars,s%lat2,s%lon2,s%num_fields/))
      grid_vars_r4 => rerank(grid_vars,mold4,(/s%inner_vars,s%nlat,s%nlon,s%kend_alloc-s%kbegin_loc+1/))

      call general_sub2grid_r_single_rank4(s,sub_vars_r4,grid_vars_r4)
   end subroutine general_sub2grid_r_single_rank11

   subroutine general_sub2grid_r_single_rank14(s,sub_vars,grid_vars)
      use m_rerank, only: rerank
      implicit none

      type(sub2grid_info),intent(in   ) :: s
      real(r_single),     intent(in   ) :: sub_vars(:)
      real(r_single),     intent(  out) :: grid_vars(:,:,:,:)

      real(r_single),pointer,dimension(:,:,:,:) :: sub_vars_r4=>NULL()
      integer(i_kind) mold4(2,2,2,2)

      sub_vars_r4 => rerank(sub_vars,mold4,(/s%inner_vars,s%lat2,s%lon2,s%num_fields/))

      call general_sub2grid_r_single_rank4(s,sub_vars_r4,grid_vars)
   end subroutine general_sub2grid_r_single_rank14

   subroutine general_sub2grid_r_single_rank4(s,sub_vars,grid_vars)
      use m_mpimod, only: gsi_mpi_comm_world
      implicit none

      type(sub2grid_info),intent(in   ) :: s
      real(r_single),     intent(in   ) :: sub_vars(s%inner_vars,s%lat2,s%lon2,s%num_fields)
      real(r_single),     intent(  out) :: grid_vars(s%inner_vars,s%nlat,s%nlon,s%kbegin_loc:s%kend_alloc)

      integer(i_long) :: ioff, isp
      integer(i_kind) :: i, j, k, n, ii, nthr, ierror
      integer(c_int)  :: rc

      if (s%num_fields <= 0) return
      if (.not. c_associated(s%ws%c_sub_vars0_r4)) call ensure_pinned_r4_(s, .false.)

      if (s%inner_vars == 1) then
         !$omp parallel do schedule(static) private(k,j,i)
         do k = 1, s%num_fields
            do j = 2, s%lon2 - 1
               do i = 2, s%lat2 - 1
                  s%ws%sub_vars0_r4(1, i-1, j-1, k) = sub_vars(1, i, j, k)
               end do
            end do
         end do
      else
         !$omp parallel do schedule(static) private(k,j,i,ii)
         do k = 1, s%num_fields
            do j = 2, s%lon2 - 1
               do i = 2, s%lat2 - 1
                  do ii = 1, s%inner_vars
                     s%ws%sub_vars0_r4(ii, i-1, j-1, k) = sub_vars(ii, i, j, k)
                  end do
               end do
            end do
         end do
      end if

      if (s%ws%comm_mode >= GSI_COMM_PERSIST_P2P .and. c_associated(s%ws%req_s2g_r4)) then
         rc = gsi_persist_exec_f(s%ws%req_s2g_r4)
      else
         call mpi_alltoallv(s%ws%sub_vars0_r4,s%recvcounts,s%rdispls,s%ws%mpi_type_r4, &
                            s%ws%work_r4,s%sendcounts,s%sdispls,s%ws%mpi_type_r4,gsi_mpi_comm_world,ierror)
      end if

      if (s%nlevs_loc > 0) then
         nthr = omp_get_max_threads()
         if (s%nlevs_loc >= nthr) then
            !$omp parallel do schedule(static) private(k,n,i,ii,ioff,isp)
            do k = s%kbegin_loc, s%kend_loc
               do n = 1, s%npe
                  ioff = s%peer_work_off_g(n) + int(k - s%kbegin_loc, i_long) * int(s%ijn(n), i_long)
                  isp  = int(s%displs_g(n), i_long)
                  do i = 1, s%ijn(n)
                     do ii = 1, s%inner_vars
                        grid_vars(ii, s%ltosi(isp + i), s%ltosj(isp + i), k) = s%ws%work_r4(ii, ioff + i)
                     end do
                  end do
               end do
            end do
         else
            !$omp parallel do collapse(2) schedule(static) private(n,k,i,ii,ioff,isp)
            do n = 1, s%npe
               do k = s%kbegin_loc, s%kend_loc
                  ioff = s%peer_work_off_g(n) + int(k - s%kbegin_loc, i_long) * int(s%ijn(n), i_long)
                  isp  = int(s%displs_g(n), i_long)
                  do i = 1, s%ijn(n)
                     do ii = 1, s%inner_vars
                        grid_vars(ii, s%ltosi(isp + i), s%ltosj(isp + i), k) = s%ws%work_r4(ii, ioff + i)
                     end do
                  end do
               end do
            end do
         end if
      end if
   end subroutine general_sub2grid_r_single_rank4

   subroutine general_grid2sub_r_single_rank11(s,grid_vars,sub_vars)
      use m_rerank, only: rerank
      implicit none

      type(sub2grid_info),intent(in   ) :: s
      real(r_single),     intent(in   ) :: grid_vars(:)
      real(r_single),     intent(inout) :: sub_vars(:)

      real(r_single),pointer,dimension(:,:,:,:) :: grid_vars_r4=>NULL()
      real(r_single),pointer,dimension(:,:,:,:) :: sub_vars_r4=>NULL()
      integer(i_kind) mold4(2,2,2,2)

      grid_vars_r4 => rerank(grid_vars,mold4,(/s%inner_vars,s%nlat,s%nlon,s%kend_alloc-s%kbegin_loc+1/))
      sub_vars_r4  => rerank(sub_vars, mold4,(/s%inner_vars,s%lat2,s%lon2,s%num_fields/))

      call general_grid2sub_r_single_rank4(s,grid_vars_r4,sub_vars_r4)
   end subroutine general_grid2sub_r_single_rank11

   subroutine general_grid2sub_r_single_rank41(s,grid_vars,sub_vars)
      use m_rerank, only: rerank
      implicit none

      type(sub2grid_info),intent(in   ) :: s
      real(r_single),     intent(in   ) :: grid_vars(s%inner_vars,s%nlat,s%nlon,s%kbegin_loc:s%kend_alloc)
      real(r_single),     intent(inout) :: sub_vars(:)

      real(r_single),pointer,dimension(:,:,:,:) :: sub_vars_r4=>NULL()
      integer(i_kind) mold4(2,2,2,2)

      sub_vars_r4 => rerank(sub_vars,mold4,(/s%inner_vars,s%lat2,s%lon2,s%num_fields/))

      call general_grid2sub_r_single_rank4(s,grid_vars,sub_vars_r4)
   end subroutine general_grid2sub_r_single_rank41

   subroutine general_grid2sub_r_single_rank4(s,grid_vars,sub_vars)
      use m_mpimod, only: gsi_mpi_comm_world
      implicit none

      type(sub2grid_info),    intent(in   ) :: s
      real(r_single),         intent(in   ) :: grid_vars(s%inner_vars,s%nlat,s%nlon,s%kbegin_loc:s%kend_alloc)
      real(r_single), target, intent(  out) :: sub_vars(s%inner_vars,s%lat2,s%lon2,s%num_fields)

      integer(i_long) :: ioff, isp
      integer(i_kind) :: i, j, k, n, ii, nthr, ierror
      integer(c_int)  :: rc

      if (s%num_fields <= 0) return
      if (.not. c_associated(s%ws%c_work_r4)) call ensure_pinned_r4_(s, .false.)

      if (s%nlevs_loc > 0) then
         nthr = omp_get_max_threads()
         if (s%nlevs_loc >= nthr) then
            !$omp parallel do schedule(static) private(k,n,i,ii,ioff,isp)
            do k = s%kbegin_loc, s%kend_loc
               do n = 1, s%npe
                  ioff = s%peer_work_off_s(n) + int(k - s%kbegin_loc, i_long) * int(s%ijn_s(n), i_long)
                  isp  = int(s%displs_s(n), i_long)
                  do i = 1, s%ijn_s(n)
                     do ii = 1, s%inner_vars
                        s%ws%work_r4(ii, ioff + i) = grid_vars(ii, s%ltosi_s(isp + i), s%ltosj_s(isp + i), k)
                     end do
                  end do
               end do
            end do
         else
            !$omp parallel do collapse(2) schedule(static) private(n,k,i,ii,ioff,isp)
            do n = 1, s%npe
               do k = s%kbegin_loc, s%kend_loc
                  ioff = s%peer_work_off_s(n) + int(k - s%kbegin_loc, i_long) * int(s%ijn_s(n), i_long)
                  isp  = int(s%displs_s(n), i_long)
                  do i = 1, s%ijn_s(n)
                     do ii = 1, s%inner_vars
                        s%ws%work_r4(ii, ioff + i) = grid_vars(ii, s%ltosi_s(isp + i), s%ltosj_s(isp + i), k)
                     end do
                  end do
               end do
            end do
         end if
      end if

      if (s%ws%comm_mode >= GSI_COMM_PERSIST_P2P .and. c_associated(s%ws%req_g2s_r4)) then
         rc = gsi_persist_exec_f(s%ws%req_g2s_r4)
         if (.not. c_associated(s%ws%bound_g2s_dst_r4, c_loc(sub_vars(1,1,1,1)))) then
            !$omp parallel do schedule(static) private(k,j,i,ii)
            do k = 1, s%num_fields
               do j = 1, s%lon2
                  do i = 1, s%lat2
                     do ii = 1, s%inner_vars
                        sub_vars(ii, i, j, k) = s%ws%g2s_recv_r4(ii, i, j, k)
                     end do
                  end do
               end do
            end do
         end if
      else
         call mpi_alltoallv(s%ws%work_r4,s%sendcounts_s,s%sdispls_s,s%ws%mpi_type_r4, &
                            sub_vars,s%recvcounts_s,s%rdispls_s,s%ws%mpi_type_r4,gsi_mpi_comm_world,ierror)
      end if
   end subroutine general_grid2sub_r_single_rank4

   ! =========================================================================
   ! OPTIMIZED DOUBLE-PRECISION SUB2GRID / GRID2SUB
   ! =========================================================================

   subroutine general_sub2grid_r_double_rank11(s,sub_vars,grid_vars)
      use m_rerank, only: rerank
      implicit none

      type(sub2grid_info),intent(in   ) :: s
      real(r_double),     intent(in   ) :: sub_vars(:)
      real(r_double),     intent(inout) :: grid_vars(:)

      real(r_double),pointer,dimension(:,:,:,:) :: sub_vars_r4=>NULL()
      real(r_double),pointer,dimension(:,:,:,:) :: grid_vars_r4=>NULL()
      integer(i_kind) mold4(2,2,2,2)

      sub_vars_r4  => rerank(sub_vars, mold4,(/s%inner_vars,s%lat2,s%lon2,s%num_fields/))
      grid_vars_r4 => rerank(grid_vars,mold4,(/s%inner_vars,s%nlat,s%nlon,s%kend_alloc-s%kbegin_loc+1/))

      call general_sub2grid_r_double_rank4(s,sub_vars_r4,grid_vars_r4)
   end subroutine general_sub2grid_r_double_rank11

   subroutine general_sub2grid_r_double_rank14(s,sub_vars,grid_vars)
      use m_rerank, only: rerank
      implicit none

      type(sub2grid_info),intent(in   ) :: s
      real(r_double),     intent(in   ) :: sub_vars(:)
      real(r_double),     intent(  out) :: grid_vars(:,:,:,:)

      real(r_double),pointer,dimension(:,:,:,:) :: sub_vars_r4=>NULL()
      integer(i_kind) mold4(2,2,2,2)

      sub_vars_r4 => rerank(sub_vars,mold4,(/s%inner_vars,s%lat2,s%lon2,s%num_fields/))

      call general_sub2grid_r_double_rank4(s,sub_vars_r4,grid_vars)
   end subroutine general_sub2grid_r_double_rank14

   subroutine general_sub2grid_r_double_rank4(s,sub_vars,grid_vars)
      use m_mpimod, only: gsi_mpi_comm_world
      implicit none

      type(sub2grid_info),intent(in   ) :: s
      real(r_double),     intent(in   ) :: sub_vars(s%inner_vars,s%lat2,s%lon2,s%num_fields)
      real(r_double),     intent(  out) :: grid_vars(s%inner_vars,s%nlat,s%nlon,s%kbegin_loc:s%kend_alloc)

      integer(i_long) :: ioff, isp
      integer(i_kind) :: i, j, k, n, ii, nthr, ierror
      integer(c_int)  :: rc

      if (s%num_fields <= 0) return
      if (.not. c_associated(s%ws%c_sub_vars0_r8)) call ensure_pinned_r8_(s, .false.)

      ! 1. Static k-scheduled OpenMP Halo Stripping (2D SIMD slice fusion)
      if (s%inner_vars == 1) then
         !$omp parallel do schedule(static) private(k,j,i)
         do k = 1, s%num_fields
            do j = 2, s%lon2 - 1
               do i = 2, s%lat2 - 1
                  s%ws%sub_vars0_r8(1, i-1, j-1, k) = sub_vars(1, i, j, k)
               end do
            end do
         end do
      else
         !$omp parallel do schedule(static) private(k,j,i,ii)
         do k = 1, s%num_fields
            do j = 2, s%lon2 - 1
               do i = 2, s%lat2 - 1
                  do ii = 1, s%inner_vars
                     s%ws%sub_vars0_r8(ii, i-1, j-1, k) = sub_vars(ii, i, j, k)
                  end do
               end do
            end do
         end do
      end if

      ! 2. Execute selected communication backend
      if (s%ws%comm_mode >= GSI_COMM_PERSIST_P2P .and. c_associated(s%ws%req_s2g_r8)) then
         rc = gsi_persist_exec_f(s%ws%req_s2g_r8)
      else
         call mpi_alltoallv(s%ws%sub_vars0_r8,s%recvcounts,s%rdispls,s%ws%mpi_type_r8, &
                            s%ws%work_r8,s%sendcounts,s%sdispls,s%ws%mpi_type_r8,gsi_mpi_comm_world,ierror)
      end if

      ! 3. Two-Regime Zero-LUT OpenMP Unpack
      if (s%nlevs_loc > 0) then
         nthr = omp_get_max_threads()
         if (s%inner_vars == 1) then
            if (s%nlevs_loc >= nthr) then
               !$omp parallel do schedule(static) private(k,n,i,ioff,isp)
               do k = s%kbegin_loc, s%kend_loc
                  do n = 1, s%npe
                     ioff = s%peer_work_off_g(n) + int(k - s%kbegin_loc, i_long) * int(s%ijn(n), i_long)
                     isp  = int(s%displs_g(n), i_long)
                     do i = 1, s%ijn(n)
                        grid_vars(1, s%ltosi(isp + i), s%ltosj(isp + i), k) = s%ws%work_r8(1, ioff + i)
                     end do
                  end do
               end do
            else
               !$omp parallel do collapse(2) schedule(static) private(n,k,i,ioff,isp)
               do n = 1, s%npe
                  do k = s%kbegin_loc, s%kend_loc
                     ioff = s%peer_work_off_g(n) + int(k - s%kbegin_loc, i_long) * int(s%ijn(n), i_long)
                     isp  = int(s%displs_g(n), i_long)
                     do i = 1, s%ijn(n)
                        grid_vars(1, s%ltosi(isp + i), s%ltosj(isp + i), k) = s%ws%work_r8(1, ioff + i)
                     end do
                  end do
               end do
            end if
         else
            if (s%nlevs_loc >= nthr) then
               !$omp parallel do schedule(static) private(k,n,i,ii,ioff,isp)
               do k = s%kbegin_loc, s%kend_loc
                  do n = 1, s%npe
                     ioff = s%peer_work_off_g(n) + int(k - s%kbegin_loc, i_long) * int(s%ijn(n), i_long)
                     isp  = int(s%displs_g(n), i_long)
                     do i = 1, s%ijn(n)
                        do ii = 1, s%inner_vars
                           grid_vars(ii, s%ltosi(isp + i), s%ltosj(isp + i), k) = s%ws%work_r8(ii, ioff + i)
                        end do
                     end do
                  end do
               end do
            else
               !$omp parallel do collapse(2) schedule(static) private(n,k,i,ii,ioff,isp)
               do n = 1, s%npe
                  do k = s%kbegin_loc, s%kend_loc
                     ioff = s%peer_work_off_g(n) + int(k - s%kbegin_loc, i_long) * int(s%ijn(n), i_long)
                     isp  = int(s%displs_g(n), i_long)
                     do i = 1, s%ijn(n)
                        do ii = 1, s%inner_vars
                           grid_vars(ii, s%ltosi(isp + i), s%ltosj(isp + i), k) = s%ws%work_r8(ii, ioff + i)
                        end do
                     end do
                  end do
               end do
            end if
         end if
      end if
   end subroutine general_sub2grid_r_double_rank4

   subroutine general_grid2sub_r_double_rank11(s,grid_vars,sub_vars)
      use m_kinds, only: r_single,i_kind
      use m_rerank, only: rerank
      implicit none

      type(sub2grid_info),intent(in   ) :: s
      real(r_double),     intent(in   ) :: grid_vars(:)
      real(r_double),     intent(inout) :: sub_vars(:)

      real(r_double),pointer,dimension(:,:,:,:) :: grid_vars_r4=>NULL()
      real(r_double),pointer,dimension(:,:,:,:) :: sub_vars_r4=>NULL()
      integer(i_kind) mold4(2,2,2,2)

      grid_vars_r4 => rerank(grid_vars,mold4,(/s%inner_vars,s%nlat,s%nlon,s%kend_alloc-s%kbegin_loc+1/))
      sub_vars_r4  => rerank(sub_vars, mold4,(/s%inner_vars,s%lat2,s%lon2,s%num_fields/))

      call general_grid2sub_r_double_rank4(s,grid_vars_r4,sub_vars_r4)
   end subroutine general_grid2sub_r_double_rank11

   subroutine general_grid2sub_r_double_rank41(s,grid_vars,sub_vars)
      use m_rerank, only: rerank
      implicit none

      type(sub2grid_info),intent(in   ) :: s
      real(r_double),     intent(in   ) :: grid_vars(s%inner_vars,s%nlat,s%nlon,s%kbegin_loc:s%kend_alloc)
      real(r_double),     intent(inout) :: sub_vars(:)

      real(r_double),pointer,dimension(:,:,:,:) :: sub_vars_r4=>NULL()
      integer(i_kind) mold4(2,2,2,2)

      sub_vars_r4 => rerank(sub_vars,mold4,(/s%inner_vars,s%lat2,s%lon2,s%num_fields/))

      call general_grid2sub_r_double_rank4(s,grid_vars,sub_vars_r4)
   end subroutine general_grid2sub_r_double_rank41

   subroutine general_grid2sub_r_double_rank4(s,grid_vars,sub_vars)
      use m_mpimod, only: gsi_mpi_comm_world
      implicit none

      type(sub2grid_info),    intent(in   ) :: s
      real(r_double),         intent(in   ) :: grid_vars(s%inner_vars,s%nlat,s%nlon,s%kbegin_loc:s%kend_alloc)
      real(r_double), target, intent(  out) :: sub_vars(s%inner_vars,s%lat2,s%lon2,s%num_fields)

      integer(i_long) :: ioff, isp
      integer(i_kind) :: i, j, k, n, ii, nthr, ierror
      integer(c_int)  :: rc

      if (s%num_fields <= 0) return
      if (.not. c_associated(s%ws%c_work_r8)) call ensure_pinned_r8_(s, .false.)

      ! 1. Two-Regime Zero-LUT OpenMP Pack
      if (s%nlevs_loc > 0) then
         nthr = omp_get_max_threads()
         if (s%inner_vars == 1) then
            if (s%nlevs_loc >= nthr) then
               !$omp parallel do schedule(static) private(k,n,i,ioff,isp)
               do k = s%kbegin_loc, s%kend_loc
                  do n = 1, s%npe
                     ioff = s%peer_work_off_s(n) + int(k - s%kbegin_loc, i_long) * int(s%ijn_s(n), i_long)
                     isp  = int(s%displs_s(n), i_long)
                     do i = 1, s%ijn_s(n)
                        s%ws%work_r8(1, ioff + i) = grid_vars(1, s%ltosi_s(isp + i), s%ltosj_s(isp + i), k)
                     end do
                  end do
               end do
            else
               !$omp parallel do collapse(2) schedule(static) private(n,k,i,ioff,isp)
               do n = 1, s%npe
                  do k = s%kbegin_loc, s%kend_loc
                     ioff = s%peer_work_off_s(n) + int(k - s%kbegin_loc, i_long) * int(s%ijn_s(n), i_long)
                     isp  = int(s%displs_s(n), i_long)
                     do i = 1, s%ijn_s(n)
                        s%ws%work_r8(1, ioff + i) = grid_vars(1, s%ltosi_s(isp + i), s%ltosj_s(isp + i), k)
                     end do
                  end do
               end do
            end if
         else
            if (s%nlevs_loc >= nthr) then
               !$omp parallel do schedule(static) private(k,n,i,ii,ioff,isp)
               do k = s%kbegin_loc, s%kend_loc
                  do n = 1, s%npe
                     ioff = s%peer_work_off_s(n) + int(k - s%kbegin_loc, i_long) * int(s%ijn_s(n), i_long)
                     isp  = int(s%displs_s(n), i_long)
                     do i = 1, s%ijn_s(n)
                        do ii = 1, s%inner_vars
                           s%ws%work_r8(ii, ioff + i) = grid_vars(ii, s%ltosi_s(isp + i), s%ltosj_s(isp + i), k)
                        end do
                     end do
                  end do
               end do
            else
               !$omp parallel do collapse(2) schedule(static) private(n,k,i,ii,ioff,isp)
               do n = 1, s%npe
                  do k = s%kbegin_loc, s%kend_loc
                     ioff = s%peer_work_off_s(n) + int(k - s%kbegin_loc, i_long) * int(s%ijn_s(n), i_long)
                     isp  = int(s%displs_s(n), i_long)
                     do i = 1, s%ijn_s(n)
                        do ii = 1, s%inner_vars
                           s%ws%work_r8(ii, ioff + i) = grid_vars(ii, s%ltosi_s(isp + i), s%ltosj_s(isp + i), k)
                        end do
                     end do
                  end do
               end do
            end if
         end if
      end if

      ! 2. Execute selected communication backend
      if (s%ws%comm_mode >= GSI_COMM_PERSIST_P2P .and. c_associated(s%ws%req_g2s_r8)) then
         rc = gsi_persist_exec_f(s%ws%req_g2s_r8)
         if (.not. c_associated(s%ws%bound_g2s_dst_r8, c_loc(sub_vars(1,1,1,1)))) then
            !$omp parallel do schedule(static) private(k,j,i,ii)
            do k = 1, s%num_fields
               do j = 1, s%lon2
                  do i = 1, s%lat2
                     do ii = 1, s%inner_vars
                        sub_vars(ii, i, j, k) = s%ws%g2s_recv_r8(ii, i, j, k)
                     end do
                  end do
               end do
            end do
         end if
      else
         call mpi_alltoallv(s%ws%work_r8,s%sendcounts_s,s%sdispls_s,s%ws%mpi_type_r8, &
                            sub_vars,s%recvcounts_s,s%rdispls_s,s%ws%mpi_type_r8,gsi_mpi_comm_world,ierror)
      end if
   end subroutine general_grid2sub_r_double_rank4

   ! =========================================================================
   ! GATHER2GRID / SCATTER2SUB / SUBE2SUBA / SUBA2SUBE (Preserved Upstream API)
   ! =========================================================================

   subroutine general_gather2grid_r_single_rank11(s,sub_vars,grid_vars,gridpe)
      use m_rerank, only: rerank
      implicit none
      type(sub2grid_info),intent(in   ) :: s
      real(r_single),     intent(in   ) :: sub_vars(:)
      real(r_single),     intent(inout) :: grid_vars(:)
      integer(i_kind),    intent(in   ) :: gridpe
      real(r_single),pointer,dimension(:,:,:) :: sub_vars_r3=>NULL(), grid_vars_r3=>NULL()
      integer(i_kind) mold3(2,2,2)

      sub_vars_r3  => rerank(sub_vars ,mold3,(/s%inner_vars,s%lat2,s%lon2/))
      grid_vars_r3 => rerank(grid_vars,mold3,(/s%inner_vars,s%nlat,s%nlon/))
      call general_gather2grid_r_single_rank3(s,sub_vars_r3,grid_vars_r3,gridpe)
   end subroutine general_gather2grid_r_single_rank11

   subroutine general_gather2grid_r_single_rank13(s,sub_vars,grid_vars,gridpe)
      use m_rerank, only: rerank
      implicit none
      type(sub2grid_info),intent(in   ) :: s
      real(r_single),     intent(in   ) :: sub_vars(:)
      real(r_single),     intent(  out) :: grid_vars(:,:,:)
      integer(i_kind),    intent(in   ) :: gridpe
      real(r_single),pointer,dimension(:,:,:) :: sub_vars_r3=>NULL()
      integer(i_kind) mold3(2,2,2)

      sub_vars_r3 => rerank(sub_vars,mold3,(/s%inner_vars,s%lat2,s%lon2/))
      call general_gather2grid_r_single_rank3(s,sub_vars_r3,grid_vars,gridpe)
   end subroutine general_gather2grid_r_single_rank13

   subroutine general_gather2grid_r_single_rank3(s,sub_vars,grid_vars,gridpe)
      use m_mpimod, only: gsi_mpi_comm_world,mpi_real4
      implicit none
      type(sub2grid_info),intent(in   ) :: s
      real(r_single),     intent(in   ) :: sub_vars(s%inner_vars,s%lat2,s%lon2)
      real(r_single),     intent(  out) :: grid_vars(s%inner_vars,s%nlat,s%nlon)
      integer(i_kind),    intent(in   ) :: gridpe

      real(r_single) :: sub_vars0(s%inner_vars,s%lat1,s%lon1)
      real(r_single) :: work(s%inner_vars,s%itotsub)
      integer(i_kind) iloc,iskip,i,i0,ii,j,j0,n,ilat,jlon,ierror,ioffset
      integer :: mpi_string
      logical :: free_type

      do j=2,s%lon2-1
         j0=j-1
         do i=2,s%lat2-1
            i0=i-1
            do ii=1,s%inner_vars
               sub_vars0(ii,i0,j0)=sub_vars(ii,i,j)
            end do
         end do
      end do

      free_type = .true.
      if (associated(s%ws)) then
         if (s%ws%mpi_type_r4 /= 0) then
            mpi_string = s%ws%mpi_type_r4
            free_type  = .false.
         end if
      end if
      if (free_type) then
         call mpi_type_contiguous(s%inner_vars,mpi_real4,mpi_string,ierror)
         call mpi_type_commit(mpi_string,ierror)
      end if

      call mpi_gatherv(sub_vars0,s%ijn(s%mype+1),mpi_string, &
                       work,s%ijn,s%displs_g,mpi_string,gridpe,gsi_mpi_comm_world,ierror)

      if (free_type) call mpi_type_free(mpi_string,ierror)

      if(s%mype==gridpe) then
         iskip=0
         iloc=0
         do n=1,s%npe
            ioffset=iskip
            do i=1,s%ijn(n)
               iloc=iloc+1
               ilat=s%ltosi(iloc)
               jlon=s%ltosj(iloc)
               do ii=1,s%inner_vars
                  grid_vars(ii,ilat,jlon)=work(ii,i + ioffset)
               end do
            end do
            iskip=iskip+s%ijn(n)
         end do
      end if
   end subroutine general_gather2grid_r_single_rank3

   subroutine general_gather2grid_r_double_rank11(s,sub_vars,grid_vars,gridpe)
      use m_rerank, only: rerank
      implicit none
      type(sub2grid_info),intent(in   ) :: s
      real(r_double),     intent(in   ) :: sub_vars(:)
      real(r_double),     intent(inout) :: grid_vars(:)
      integer(i_kind),    intent(in   ) :: gridpe
      real(r_double),pointer,dimension(:,:,:) :: sub_vars_r3=>NULL(), grid_vars_r3=>NULL()
      integer(i_kind) mold3(2,2,2)

      sub_vars_r3  => rerank(sub_vars, mold3,(/s%inner_vars,s%lat2,s%lon2/))
      grid_vars_r3 => rerank(grid_vars,mold3,(/s%inner_vars,s%nlat,s%nlon/))
      call general_gather2grid_r_double_rank3(s,sub_vars_r3,grid_vars_r3,gridpe)
   end subroutine general_gather2grid_r_double_rank11

   subroutine general_gather2grid_r_double_rank13(s,sub_vars,grid_vars,gridpe)
      use m_rerank, only: rerank
      implicit none
      type(sub2grid_info),intent(in   ) :: s
      real(r_double),     intent(in   ) :: sub_vars(:)
      real(r_double),     intent(  out) :: grid_vars(:,:,:)
      integer(i_kind),    intent(in   ) :: gridpe
      real(r_double),pointer,dimension(:,:,:) :: sub_vars_r3=>NULL()
      integer(i_kind) mold3(2,2,2)

      sub_vars_r3 => rerank(sub_vars,mold3,(/s%inner_vars,s%lat2,s%lon2/))
      call general_gather2grid_r_double_rank3(s,sub_vars_r3,grid_vars,gridpe)
   end subroutine general_gather2grid_r_double_rank13

   subroutine general_gather2grid_r_double_rank3(s,sub_vars,grid_vars,gridpe)
      use m_mpimod, only: gsi_mpi_comm_world,mpi_real8
      implicit none
      type(sub2grid_info),intent(in   ) :: s
      real(r_double),     intent(in   ) :: sub_vars(s%inner_vars,s%lat2,s%lon2)
      real(r_double),     intent(  out) :: grid_vars(s%inner_vars,s%nlat,s%nlon)
      integer(i_kind),    intent(in   ) :: gridpe

      real(r_double) :: sub_vars0(s%inner_vars,s%lat1,s%lon1)
      real(r_double) :: work(s%inner_vars,max(s%iglobal,s%itotsub))
      real(r_double) :: temp(s%inner_vars,max(s%iglobal,s%itotsub))
      integer(i_kind) iloc,iskip,i,i0,ii,j,j0,n,ilat,jlon,ierror
      integer :: mpi_string
      logical :: free_type

      do j=2,s%lon2-1
         j0=j-1
         do i=2,s%lat2-1
            i0=i-1
            do ii=1,s%inner_vars
               sub_vars0(ii,i0,j0)=sub_vars(ii,i,j)
            end do
         end do
      end do

      free_type = .true.
      if (associated(s%ws)) then
         if (s%ws%mpi_type_r8 /= 0) then
            mpi_string = s%ws%mpi_type_r8
            free_type  = .false.
         end if
      end if
      if (free_type) then
         call mpi_type_contiguous(s%inner_vars,mpi_real8,mpi_string,ierror)
         call mpi_type_commit(mpi_string,ierror)
      end if

      call mpi_gatherv(sub_vars0,s%ijn(s%mype+1),mpi_string, &
                       work,s%ijn,s%displs_g,mpi_string,gridpe,gsi_mpi_comm_world,ierror)

      if (free_type) call mpi_type_free(mpi_string,ierror)

      if(s%mype==gridpe) then
         iskip=0
         iloc=0
         do n=1,s%npe
            do i=1,s%ijn(n)
               iloc=iloc+1
               do ii=1,s%inner_vars
                  temp(ii,iloc)=work(ii,i + iskip)
               end do
            end do
            iskip=iskip+s%ijn(n)
         end do

         do n=1,s%iglobal
            ilat=s%ltosi(n)
            jlon=s%ltosj(n)
            do ii=1,s%inner_vars
               grid_vars(ii,ilat,jlon)=temp(ii,n)
            end do
         end do
      end if
   end subroutine general_gather2grid_r_double_rank3

   subroutine general_scatter2sub_r_single_rank11(s,grid_vars,sub_vars,gridpe)
      use m_rerank, only: rerank
      implicit none
      type(sub2grid_info),intent(in   ) :: s
      real(r_single),     intent(in   ) :: grid_vars(:)
      real(r_single),     intent(inout) :: sub_vars(:)
      integer(i_kind),    intent(in   ) :: gridpe
      real(r_single),pointer,dimension(:,:,:) :: grid_vars_r3=>NULL(), sub_vars_r3=>NULL()
      integer(i_kind) mold3(2,2,2)

      grid_vars_r3 => rerank(grid_vars,mold3,(/s%inner_vars,s%nlat,s%nlon/))
      sub_vars_r3  => rerank(sub_vars, mold3,(/s%inner_vars,s%lat2,s%lon2/))
      call general_scatter2sub_r_single_rank3(s,grid_vars_r3,sub_vars_r3,gridpe)
   end subroutine general_scatter2sub_r_single_rank11

   subroutine general_scatter2sub_r_single_rank31(s,grid_vars,sub_vars,gridpe)
      use m_rerank, only: rerank
      implicit none
      type(sub2grid_info),intent(in   ) :: s
      real(r_single),     intent(in   ) :: grid_vars(s%inner_vars,s%nlat,s%nlon)
      real(r_single),     intent(inout) :: sub_vars(:)
      integer(i_kind),    intent(in   ) :: gridpe
      real(r_single),pointer,dimension(:,:,:) :: sub_vars_r3=>NULL()
      integer(i_kind) mold3(2,2,2)

      sub_vars_r3 => rerank(sub_vars,mold3,(/s%inner_vars,s%lat2,s%lon2/))
      call general_scatter2sub_r_single_rank3(s,grid_vars,sub_vars_r3,gridpe)
   end subroutine general_scatter2sub_r_single_rank31

   subroutine general_scatter2sub_r_single_rank3(s,grid_vars,sub_vars,gridpe)
      use m_mpimod, only: gsi_mpi_comm_world,mpi_real4
      implicit none
      type(sub2grid_info),intent(in   ) :: s
      real(r_single),     intent(in   ) :: grid_vars(s%inner_vars,s%nlat,s%nlon)
      real(r_single),     intent(  out) :: sub_vars(s%inner_vars,s%lat2,s%lon2)
      integer(i_kind),    intent(in   ) :: gridpe

      real(r_single) :: temp(s%inner_vars,s%itotsub)
      integer(i_kind) ii,n,ilat,jlon,ierror
      integer :: mpi_string
      logical :: free_type

      if(s%mype==gridpe) then
         do n=1,s%itotsub
            ilat=s%ltosi_s(n) ; jlon=s%ltosj_s(n)
            do ii=1,s%inner_vars
               temp(ii,n)=grid_vars(ii,ilat,jlon)
            end do
         end do
      end if

      free_type = .true.
      if (associated(s%ws)) then
         if (s%ws%mpi_type_r4 /= 0) then
            mpi_string = s%ws%mpi_type_r4
            free_type  = .false.
         end if
      end if
      if (free_type) then
         call mpi_type_contiguous(s%inner_vars,mpi_real4,mpi_string,ierror)
         call mpi_type_commit(mpi_string,ierror)
      end if

      call mpi_scatterv(temp,s%ijn_s,s%displs_s,mpi_string, &
                        sub_vars,s%ijn_s(s%mype+1),mpi_string,gridpe,gsi_mpi_comm_world,ierror)
      if (free_type) call mpi_type_free(mpi_string,ierror)
   end subroutine general_scatter2sub_r_single_rank3

   subroutine general_scatter2sub_r_double_rank11(s,grid_vars,sub_vars,gridpe)
      use m_rerank, only: rerank
      implicit none
      type(sub2grid_info),intent(in   ) :: s
      real(r_double),     intent(in   ) :: grid_vars(:)
      real(r_double),     intent(inout) :: sub_vars(:)
      integer(i_kind),    intent(in   ) :: gridpe
      real(r_double),pointer,dimension(:,:,:) :: grid_vars_r3=>NULL(), sub_vars_r3=>NULL()
      integer(i_kind) mold3(2,2,2)

      grid_vars_r3 => rerank(grid_vars,mold3,(/s%inner_vars,s%nlat,s%nlon/))
      sub_vars_r3  => rerank(sub_vars, mold3,(/s%inner_vars,s%lat2,s%lon2/))
      call general_scatter2sub_r_double_rank3(s,grid_vars_r3,sub_vars_r3,gridpe)
   end subroutine general_scatter2sub_r_double_rank11

   subroutine general_scatter2sub_r_double_rank31(s,grid_vars,sub_vars,gridpe)
      use m_rerank, only: rerank
      implicit none
      type(sub2grid_info),intent(in   ) :: s
      real(r_double),     intent(in   ) :: grid_vars(s%inner_vars,s%nlat,s%nlon)
      real(r_double),     intent(inout) :: sub_vars(:)
      integer(i_kind),    intent(in   ) :: gridpe
      real(r_double),pointer,dimension(:,:,:) :: sub_vars_r3=>NULL()
      integer(i_kind) mold3(2,2,2)

      sub_vars_r3 => rerank(sub_vars,mold3,(/s%inner_vars,s%lat2,s%lon2/))
      call general_scatter2sub_r_double_rank3(s,grid_vars,sub_vars_r3,gridpe)
   end subroutine general_scatter2sub_r_double_rank31

   subroutine general_scatter2sub_r_double_rank3(s,grid_vars,sub_vars,gridpe)
      use m_mpimod, only: gsi_mpi_comm_world,mpi_real8
      implicit none
      type(sub2grid_info),intent(in   ) :: s
      real(r_double),     intent(in   ) :: grid_vars(s%inner_vars,s%nlat,s%nlon)
      real(r_double),     intent(  out) :: sub_vars(s%inner_vars,s%lat2,s%lon2)
      integer(i_kind),    intent(in   ) :: gridpe

      real(r_double) :: temp(s%inner_vars,s%itotsub)
      integer(i_kind) ii,n,ilat,jlon,ierror
      integer :: mpi_string
      logical :: free_type

      if(s%mype==gridpe) then
         do n=1,s%itotsub
            ilat=s%ltosi_s(n) ; jlon=s%ltosj_s(n)
            do ii=1,s%inner_vars
               temp(ii,n)=grid_vars(ii,ilat,jlon)
            end do
         end do
      end if

      free_type = .true.
      if (associated(s%ws)) then
         if (s%ws%mpi_type_r8 /= 0) then
            mpi_string = s%ws%mpi_type_r8
            free_type  = .false.
         end if
      end if
      if (free_type) then
         call mpi_type_contiguous(s%inner_vars,mpi_real8,mpi_string,ierror)
         call mpi_type_commit(mpi_string,ierror)
      end if

      call mpi_scatterv(temp,s%ijn_s,s%displs_s,mpi_string, &
                        sub_vars,s%ijn_s(s%mype+1),mpi_string,gridpe,gsi_mpi_comm_world,ierror)
      if (free_type) call mpi_type_free(mpi_string,ierror)
   end subroutine general_scatter2sub_r_double_rank3

   subroutine general_sube2suba_r_single_rank1(se,sa,p_e2a,sube_vars,suba_vars,regional)
      use egrid2agrid_mod, only: g_egrid2agrid,egrid2agrid_parm
      use m_rerank, only: rerank
      implicit none
      type(sub2grid_info),   intent(in   ) :: se,sa
      type(egrid2agrid_parm),intent(in   ) :: p_e2a
      real(r_single),        intent(in   ) :: sube_vars(:)
      real(r_single),        intent(inout) :: suba_vars(:)
      logical,               intent(in   ) :: regional
      real(r_single),pointer,dimension(:,:,:,:) :: sube_vars_r4=>NULL(), suba_vars_r4=>NULL()
      integer(i_kind) mold4(2,2,2,2)

      sube_vars_r4 => rerank(sube_vars,mold4,(/se%inner_vars,se%lat2,se%lon2,se%num_fields/))
      suba_vars_r4 => rerank(suba_vars,mold4,(/sa%inner_vars,sa%lat2,sa%lon2,sa%num_fields/))
      call general_sube2suba_r_single_rank4(se,sa,p_e2a,sube_vars_r4,suba_vars_r4,regional)
   end subroutine general_sube2suba_r_single_rank1

   subroutine general_sube2suba_r_single_rank4(se,sa,p_e2a,sube_vars,suba_vars,regional)
      use egrid2agrid_mod, only: g_egrid2agrid,egrid2agrid_parm
      implicit none
      type(sub2grid_info),   intent(in   ) :: se,sa
      type(egrid2agrid_parm),intent(in   ) :: p_e2a
      real(r_single),        intent(in   ) :: sube_vars(se%inner_vars,se%lat2,se%lon2,se%num_fields)
      real(r_single),        intent(  out) :: suba_vars(sa%inner_vars,sa%lat2,sa%lon2,sa%num_fields)
      logical,               intent(in   ) :: regional

      real(r_single),allocatable:: gride_vars(:,:,:,:),grida_vars(:,:,:,:)
      logical,allocatable :: vectorx(:)
      integer(i_kind) k

      allocate(gride_vars(se%inner_vars,se%nlat,se%nlon,se%kbegin_loc:se%kend_alloc))
      call general_sub2grid_r_single_rank4(se,sube_vars,gride_vars)
      allocate(grida_vars(sa%inner_vars,sa%nlat,sa%nlon,sa%kbegin_loc:sa%kend_alloc))
      allocate(vectorx(sa%kbegin_loc:sa%kend_alloc))
      if(regional) then
         write(6,*)' not ready for regional dual_res yet'
         call mpi_finalize(k)
         stop
      else
         do k=se%kbegin_loc,se%kend_loc
            vectorx(k)=se%vector(k)
         end do
         call g_egrid2agrid(p_e2a,gride_vars,grida_vars,se%kbegin_loc,se%kend_loc,vectorx)
      end if
      deallocate(gride_vars,vectorx)
      call general_grid2sub_r_single_rank4(sa,grida_vars,suba_vars)
      deallocate(grida_vars)
   end subroutine general_sube2suba_r_single_rank4

   subroutine general_sube2suba_r_double_rank1(se,sa,p_e2a,sube_vars,suba_vars,regional)
      use egrid2agrid_mod, only: g_egrid2agrid,egrid2agrid_parm
      use m_rerank, only: rerank
      implicit none
      type(sub2grid_info),   intent(in   ) :: se,sa
      type(egrid2agrid_parm),intent(in   ) :: p_e2a
      real(r_double),        intent(in   ) :: sube_vars(:)
      real(r_double),        intent(inout) :: suba_vars(:)
      logical,               intent(in   ) :: regional
      real(r_double),pointer,dimension(:,:,:,:) :: sube_vars_r4=>NULL(), suba_vars_r4=>NULL()
      integer(i_kind) mold4(2,2,2,2)

      sube_vars_r4 => rerank(sube_vars,mold4,(/se%inner_vars,se%lat2,se%lon2,se%num_fields/))
      suba_vars_r4 => rerank(suba_vars,mold4,(/sa%inner_vars,sa%lat2,sa%lon2,sa%num_fields/))
      call general_sube2suba_r_double_rank4(se,sa,p_e2a,sube_vars_r4,suba_vars_r4,regional)
   end subroutine general_sube2suba_r_double_rank1

   subroutine general_sube2suba_r_double_rank4(se,sa,p_e2a,sube_vars,suba_vars,regional)
      use egrid2agrid_mod, only: egrid2agrid,g_egrid2agrid,egrid2agrid_parm
      implicit none
      type(sub2grid_info),   intent(in   ) :: se,sa
      type(egrid2agrid_parm),intent(in   ) :: p_e2a
      real(r_double),        intent(in   ) :: sube_vars(se%inner_vars,se%lat2,se%lon2,se%num_fields)
      real(r_double),        intent(  out) :: suba_vars(sa%inner_vars,sa%lat2,sa%lon2,sa%num_fields)
      logical,               intent(in   ) :: regional

      real(r_double),allocatable:: gride_vars(:,:,:,:),grida_vars(:,:,:,:)
      logical,allocatable :: vectorx(:)
      integer(i_kind) k

      allocate(gride_vars(se%inner_vars,se%nlat,se%nlon,se%kbegin_loc:se%kend_alloc))
      call general_sub2grid_r_double_rank4(se,sube_vars,gride_vars)
      allocate(grida_vars(sa%inner_vars,sa%nlat,sa%nlon,sa%kbegin_loc:sa%kend_alloc))
      allocate(vectorx(sa%kbegin_loc:sa%kend_alloc))
      if(regional) then
         call egrid2agrid(p_e2a,gride_vars,grida_vars,se%kbegin_loc,se%kend_loc)
      else
         do k=se%kbegin_loc,se%kend_loc
            vectorx(k)=se%vector(k)
         end do
         call g_egrid2agrid(p_e2a,gride_vars,grida_vars,se%kbegin_loc,se%kend_loc,vectorx)
      end if
      deallocate(gride_vars,vectorx)
      call general_grid2sub_r_double_rank4(sa,grida_vars,suba_vars)
      deallocate(grida_vars)
   end subroutine general_sube2suba_r_double_rank4

   subroutine general_sube2suba_r_single_rank1_ad(se,sa,p_e2a,sube_vars,suba_vars,regional)
      use egrid2agrid_mod, only: g_egrid2agrid_ad,egrid2agrid_parm
      use m_rerank, only: rerank
      implicit none
      type(sub2grid_info),   intent(in   ) :: se,sa
      type(egrid2agrid_parm),intent(in   ) :: p_e2a
      real(r_single),        intent(inout) :: sube_vars(:)
      real(r_single),        intent(in   ) :: suba_vars(:)
      logical,               intent(in   ) :: regional
      real(r_single),pointer,dimension(:,:,:,:) :: sube_vars_r4=>NULL(), suba_vars_r4=>NULL()
      integer(i_kind) mold4(2,2,2,2)

      sube_vars_r4 => rerank(sube_vars,mold4,(/se%inner_vars,se%lat2,se%lon2,se%num_fields/))
      suba_vars_r4 => rerank(suba_vars,mold4,(/sa%inner_vars,sa%lat2,sa%lon2,sa%num_fields/))
      call general_sube2suba_r_single_rank4_ad(se,sa,p_e2a,sube_vars_r4,suba_vars_r4,regional)
   end subroutine general_sube2suba_r_single_rank1_ad

   subroutine general_sube2suba_r_single_rank4_ad(se,sa,p_e2a,sube_vars,suba_vars,regional)
      use egrid2agrid_mod, only: egrid2agrid_ad,g_egrid2agrid_ad,egrid2agrid_parm
      implicit none
      type(sub2grid_info),   intent(in   ) :: se,sa
      type(egrid2agrid_parm),intent(in   ) :: p_e2a
      real(r_single),        intent(  out) :: sube_vars(se%inner_vars,se%lat2,se%lon2,se%num_fields)
      real(r_single),        intent(in   ) :: suba_vars(sa%inner_vars,sa%lat2,sa%lon2,sa%num_fields)
      logical,               intent(in   ) :: regional

      real(r_single),allocatable:: gride_vars(:,:,:,:),grida_vars(:,:,:,:)
      logical,allocatable :: vectorx(:)
      integer(i_kind) k

      allocate(grida_vars(sa%inner_vars,sa%nlat,sa%nlon,sa%kbegin_loc:sa%kend_alloc))
      call general_sub2grid_r_single_rank4(sa,suba_vars,grida_vars)
      allocate(gride_vars(se%inner_vars,se%nlat,se%nlon,se%kbegin_loc:se%kend_alloc))
      allocate(vectorx(sa%kbegin_loc:sa%kend_alloc))
      if(regional) then
         call egrid2agrid_ad(p_e2a,gride_vars,grida_vars,se%kbegin_loc,se%kend_loc)
      else
         do k=se%kbegin_loc,se%kend_loc
            vectorx(k)=se%vector(k)
         end do
         call g_egrid2agrid_ad(p_e2a,gride_vars,grida_vars,se%kbegin_loc,se%kend_loc,vectorx)
      end if
      deallocate(grida_vars,vectorx)
      call general_grid2sub_r_single_rank4(se,gride_vars,sube_vars)
      deallocate(gride_vars)
   end subroutine general_sube2suba_r_single_rank4_ad

   subroutine general_sube2suba_r_double_rank1_ad(se,sa,p_e2a,sube_vars,suba_vars,regional)
      use egrid2agrid_mod, only: g_egrid2agrid_ad,egrid2agrid_parm
      use m_rerank, only: rerank
      implicit none
      type(sub2grid_info),   intent(in   ) :: se,sa
      type(egrid2agrid_parm),intent(in   ) :: p_e2a
      real(r_double),        intent(inout) :: sube_vars(:)
      real(r_double),        intent(in   ) :: suba_vars(:)
      logical,               intent(in   ) :: regional
      real(r_double),pointer,dimension(:,:,:,:) :: sube_vars_r4=>NULL(), suba_vars_r4=>NULL()
      integer(i_kind) mold4(2,2,2,2)

      sube_vars_r4 => rerank(sube_vars,mold4,(/se%inner_vars,se%lat2,se%lon2,se%num_fields/))
      suba_vars_r4 => rerank(suba_vars,mold4,(/sa%inner_vars,sa%lat2,sa%lon2,sa%num_fields/))
      call general_sube2suba_r_double_rank4_ad(se,sa,p_e2a,sube_vars_r4,suba_vars_r4,regional)
   end subroutine general_sube2suba_r_double_rank1_ad

   subroutine general_sube2suba_r_double_rank4_ad(se,sa,p_e2a,sube_vars,suba_vars,regional)
      use egrid2agrid_mod, only: egrid2agrid_ad,g_egrid2agrid_ad,egrid2agrid_parm
      implicit none
      type(sub2grid_info),   intent(in   ) :: se,sa
      type(egrid2agrid_parm),intent(in   ) :: p_e2a
      real(r_double),        intent(  out) :: sube_vars(se%inner_vars,se%lat2,se%lon2,se%num_fields)
      real(r_double),        intent(in   ) :: suba_vars(sa%inner_vars,sa%lat2,sa%lon2,sa%num_fields)
      logical,               intent(in   ) :: regional

      real(r_double),allocatable:: gride_vars(:,:,:,:),grida_vars(:,:,:,:)
      logical,allocatable :: vectorx(:)
      integer(i_kind) k

      allocate(grida_vars(sa%inner_vars,sa%nlat,sa%nlon,sa%kbegin_loc:sa%kend_alloc))
      call general_sub2grid_r_double_rank4(sa,suba_vars,grida_vars)
      allocate(gride_vars(se%inner_vars,se%nlat,se%nlon,se%kbegin_loc:se%kend_alloc))
      allocate(vectorx(sa%kbegin_loc:sa%kend_alloc))
      if(regional) then
         call egrid2agrid_ad(p_e2a,gride_vars,grida_vars,se%kbegin_loc,se%kend_loc)
      else
         do k=se%kbegin_loc,se%kend_loc
            vectorx(k)=se%vector(k)
         end do
         call g_egrid2agrid_ad(p_e2a,gride_vars,grida_vars,se%kbegin_loc,se%kend_loc,vectorx)
      end if
      deallocate(grida_vars,vectorx)
      call general_grid2sub_r_double_rank4(se,gride_vars,sube_vars)
      deallocate(gride_vars)
   end subroutine general_sube2suba_r_double_rank4_ad

   subroutine general_suba2sube_r_single_rank1(sa,se,p_e2a,suba_vars,sube_vars,regional)
      use egrid2agrid_mod, only: g_agrid2egrid,egrid2agrid_parm
      use m_rerank, only: rerank
      implicit none
      type(sub2grid_info),   intent(in   ) :: sa,se
      type(egrid2agrid_parm),intent(in   ) :: p_e2a
      real(r_single),        intent(in   ) :: suba_vars(:)
      real(r_single),        intent(inout) :: sube_vars(:)
      logical,               intent(in   ) :: regional
      real(r_single),pointer,dimension(:,:,:,:) :: suba_vars_r4=>NULL(), sube_vars_r4=>NULL()
      integer(i_kind) mold4(2,2,2,2)

      suba_vars_r4 => rerank(suba_vars,mold4,(/sa%inner_vars,sa%lat2,sa%lon2,sa%num_fields/))
      sube_vars_r4 => rerank(sube_vars,mold4,(/se%inner_vars,se%lat2,se%lon2,se%num_fields/))
      call general_suba2sube_r_single_rank4(sa,se,p_e2a,suba_vars_r4,sube_vars_r4,regional)
   end subroutine general_suba2sube_r_single_rank1

   subroutine general_suba2sube_r_single_rank4(sa,se,p_e2a,suba_vars,sube_vars,regional)
      use egrid2agrid_mod, only: g_agrid2egrid,egrid2agrid_parm
      implicit none
      type(sub2grid_info),   intent(in   ) :: sa,se
      type(egrid2agrid_parm),intent(in   ) :: p_e2a
      real(r_single),        intent(in   ) :: suba_vars(sa%inner_vars,sa%lat2,sa%lon2,sa%num_fields)
      real(r_single),        intent(  out) :: sube_vars(se%inner_vars,se%lat2,se%lon2,se%num_fields)
      logical,               intent(in   ) :: regional

      real(r_single),allocatable:: gride_vars(:,:,:,:),grida_vars(:,:,:,:)
      logical,allocatable :: vectorx(:)
      integer(i_kind) k

      allocate(grida_vars(sa%inner_vars,sa%nlat,sa%nlon,sa%kbegin_loc:sa%kend_alloc))
      call general_sub2grid_r_single_rank4(sa,suba_vars,grida_vars)
      allocate(gride_vars(se%inner_vars,se%nlat,se%nlon,se%kbegin_loc:se%kend_alloc))
      allocate(vectorx(sa%kbegin_loc:sa%kend_alloc))
      if(regional) then
         write(6,*)' not ready for regional dual_res yet'
         call mpi_finalize(k)
         stop
      else
         do k=se%kbegin_loc,se%kend_loc
            vectorx(k)=se%vector(k)
         end do
         call g_agrid2egrid(p_e2a,grida_vars,gride_vars,se%kbegin_loc,se%kend_loc,vectorx)
      end if
      deallocate(grida_vars,vectorx)
      call general_grid2sub_r_single_rank4(se,gride_vars,sube_vars)
      deallocate(gride_vars)
   end subroutine general_suba2sube_r_single_rank4

   subroutine general_suba2sube_r_double_rank1(sa,se,p_e2a,suba_vars,sube_vars,regional)
      use egrid2agrid_mod, only: g_agrid2egrid,egrid2agrid_parm
      use m_rerank, only: rerank
      implicit none
      type(sub2grid_info),   intent(in   ) :: sa,se
      type(egrid2agrid_parm),intent(in   ) :: p_e2a
      real(r_double),        intent(in   ) :: suba_vars(:)
      real(r_double),        intent(inout) :: sube_vars(:)
      logical,               intent(in   ) :: regional
      real(r_double),pointer,dimension(:,:,:,:) :: suba_vars_r4=>NULL(), sube_vars_r4=>NULL()
      integer(i_kind) mold4(2,2,2,2)

      suba_vars_r4 => rerank(suba_vars,mold4,(/sa%inner_vars,sa%lat2,sa%lon2,sa%num_fields/))
      sube_vars_r4 => rerank(sube_vars,mold4,(/se%inner_vars,se%lat2,se%lon2,se%num_fields/))
      call general_suba2sube_r_double_rank4(sa,se,p_e2a,suba_vars_r4,sube_vars_r4,regional)
   end subroutine general_suba2sube_r_double_rank1

   subroutine general_suba2sube_r_double_rank4(sa,se,p_e2a,suba_vars,sube_vars,regional)
      use egrid2agrid_mod, only: agrid2egrid,g_agrid2egrid,egrid2agrid_parm
      implicit none
      type(sub2grid_info),   intent(in   ) :: sa,se
      type(egrid2agrid_parm),intent(in   ) :: p_e2a
      real(r_double),        intent(in   ) :: suba_vars(sa%inner_vars,sa%lat2,sa%lon2,sa%num_fields)
      real(r_double),        intent(  out) :: sube_vars(se%inner_vars,se%lat2,se%lon2,se%num_fields)
      logical,               intent(in   ) :: regional

      real(r_double),allocatable:: gride_vars(:,:,:,:),grida_vars(:,:,:,:)
      logical,allocatable :: vectorx(:)
      integer(i_kind) k

      allocate(grida_vars(sa%inner_vars,sa%nlat,sa%nlon,sa%kbegin_loc:sa%kend_alloc))
      call general_sub2grid_r_double_rank4(sa,suba_vars,grida_vars)
      allocate(gride_vars(se%inner_vars,se%nlat,se%nlon,se%kbegin_loc:se%kend_alloc))
      allocate(vectorx(sa%kbegin_loc:sa%kend_alloc))
      if(regional) then
         call agrid2egrid(p_e2a,grida_vars,gride_vars,se%kbegin_loc,se%kend_loc)
      else
         do k=se%kbegin_loc,se%kend_loc
            vectorx(k)=se%vector(k)
         end do
         call g_agrid2egrid(p_e2a,grida_vars,gride_vars,se%kbegin_loc,se%kend_loc,vectorx)
      end if
      deallocate(grida_vars,vectorx)
      call general_grid2sub_r_double_rank4(se,gride_vars,sube_vars)
      deallocate(gride_vars)
   end subroutine general_suba2sube_r_double_rank4

end module general_sub2grid_mod
