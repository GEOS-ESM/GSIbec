module m_read_gfsens
!$$$ module documentation block
!                .      .    .                                       .
! module:   m_read_gfsens
!   prgmmr: todling          org: np22                date: 2024-01-01
!
! abstract: Parallel reading and MPI scattering of GFS gaussian grid ensemble
!           members from NetCDF4 files.  Analogous to m_read_geosens.f90.
!
! program history log:
!   2024-01-01  initial version following m_read_geosens.f90 structure
!
! subroutines included:
!   sub gfs_readens - read and scatter all ensemble members
!
! attributes:
!   language: Fortran 90 and/or above
!
!$$$

  use m_kinds, only: i_kind, r_kind
  use m_mpimod, only: gsi_mpi_comm_world,nxpe,nype
  use mpeu_util, only: die

  use gsi_bundlemod, only: gsi_bundle
  use gsi_bundlemod, only: gsi_bundlegetpointer

  use gridmod, only: nsig
  use control_vectors, only: nc2d, nc3d
  use control_vectors, only: cvars2d, cvars3d

  use general_sub2grid_mod, only: sub2grid_info
  use m_grid2sub1var, only: grid2sub1var

  use netcdf
  implicit none

  character(len=*), parameter :: myname = 'm_read_gfsens'
  private
  public gfs_readens

  interface gfs_readens
     module procedure read_gfsens_
     module procedure read_gfsens_new_
     module procedure read_gfsens_multimember_
  end interface

  integer(i_kind), allocatable, dimension(:) :: spec_send
  integer(i_kind), allocatable, dimension(:) :: disp_spec
  integer(i_kind) :: nlat_g, nlon_g, iglobal, nsig1o

  integer, parameter :: numfiles = 1

  ! Subcommunicator
  integer :: read_comm, write_comm

  ! MPI_Info
  integer :: info

  ! spread_comm communicator is used to distribute reads to all nodes in the job
  integer :: node_comm, spread_comm, node_count
  integer :: local_rank, spread_mype, is_node_leader, total_nodes, batch_size
  integer, allocatable :: spread_to_world(:)
  integer, allocatable :: reqs_p1(:), reqs_p2(:)

  integer :: my_var_index
  integer :: ntotallev
  integer :: mype_lbegin,mype_lend
  integer :: mype_vartype
  integer :: mype_fileid
  integer :: cached_globalsizes(2)=0  ! Local copy of the grid dimensions needed in order to track changes (dual resolution cases)
  logical :: first_pass = .true. ! Some arrays need only be allocated once
  logical :: need_to_reallocate_ps = .false. ! Some arrays need only be allocated once
  character(len=72) :: mype_varname

  integer(kind=4), allocatable :: LevelToProcMap(:), LevelToVariableMap(:), LevelToLevelMap(:), VarToVarMap(:)
  integer(kind=4), allocatable :: nc_vartype(:), numvarfile(:), nlevpervar(:)
  character(len=72), allocatable :: varnames(:)
  character(len=NF90_MAX_NAME), allocatable :: FileNamesToProcess(:)  ! This holds all the file names for a given ensemble member

contains

subroutine read_gfsens_new_(sgrid, xx, filename, npe, mype)
  implicit none
  type(sub2grid_info), intent(in)    :: sgrid
  type(gsi_bundle),    intent(inout) :: xx(:)
  character(len=*),    intent(in)    :: filename(:)
  integer,             intent(in)    :: npe, mype
  character(len=len(filename)), allocatable :: filenames_2d(:,:)

  allocate(filenames_2d(1, size(filename)))
  filenames_2d(1, :) = filename(:)
  call read_gfsens_multimember_(sgrid, xx, filenames_2d, npe, mype)
  deallocate(filenames_2d)
end subroutine read_gfsens_new_

subroutine read_gfsens_multimember_(sgrid, xx, filenames, npe, mype)
  use TwoPhaseScatterGather_JEDIGlobal
  use netcdf
  use mpi
  use constants, only: fv
  use, intrinsic :: iso_c_binding
  implicit none

  real(4), parameter :: Pa_to_cb = 1.0e-3_4
  integer, parameter :: TILE_B = 32  ! Cache-blocking tile size for OpenMP transpose
  character(len=*), parameter :: myname_ = myname//'::read_gfsens_multimember_'

  type(sub2grid_info), intent(in)    :: sgrid
  type(gsi_bundle),    intent(inout) :: xx(:)
  character(len=*),    intent(in)    :: filenames(:,:) ! (nfiles_per_ens, ens_count)
  integer,             intent(in)    :: npe, mype

  type(twophase_decomp) :: tpds
  integer :: nfiles_per_ens, ens_count
  integer :: node_comm, spread_comm, local_rank, spread_mype, is_node_leader, total_nodes, batch_size
  integer, allocatable :: spread_to_world(:)

  ! Bundle & file variable discovery (supports arbitrary split of variables across nfiles_per_ens)
  integer :: n_cand_vars, nvars, i, j, k, f, v, iret, ierr, ncid, var_id, ndim, xtype
  integer :: dimids(4), dimlen, ntotallev_one, ntotallev_pass
  character(len=72), allocatable :: cand_gsi_names(:), cand_file_names(:)
  integer, allocatable :: cand_is_2d(:), cand_true_idx(:), cand_fileid(:), cand_nlev(:), cand_xtype(:)
  character(len=72), allocatable :: bundle_vars(:), varnames(:)
  integer, allocatable :: bundle_is_2d(:), bundle_true_idx(:), var_fileid(:)
  integer(kind=4), allocatable :: nlevpervar(:), nc_vartype(:), VarToVarMap(:)

  ! Multi-member grouping
  integer :: min_ranks_per_member, target_groups, n_groups, ranks_per_group
  integer :: my_group, my_group_rank, n_active_in_pass
  integer, allocatable :: grp_fileid(:), grp_lvlbegin(:), grp_lvlend(:)
  character(len=72), allocatable :: grp_varname(:)
  integer(kind=4), allocatable :: grp_nlev(:)

  ! Per-rank assignment inside its member group
  integer :: mype_fileid, mype_lbegin, mype_lend, mype_nlev, mype_vartype
  character(len=72) :: mype_varname
  integer :: file_idx_t, file_idx_q, file_idx_u, file_idx_v, l_counter
  integer :: partner_tq_world, partner_uv_world

  ! Lookup maps for a single member and for a multi-member pass
  integer(kind=4), allocatable :: BaseLevelToGroupRank(:), BaseLevelToVar(:), BaseLevelToLev(:)
  integer(kind=4), allocatable :: PassLevelToMember(:), PassLevelToProc(:), PassLevelToVar(:), PassLevelToLev(:)

  ! Read, transpose, & pole buffers (allocated ONCE outside member loop)
  real(4), allocatable, target, asynchronous :: d4r4(:,:,:), d4r4_t(:,:,:)
  real(8), allocatable, target, asynchronous :: d4r8(:,:,:), d4r8_t(:,:,:)
  real(4), allocatable :: q_chunk_r4(:,:,:), uv_send_r4(:,:), uv_recv_r4(:,:)
  real(4), allocatable :: clons(:), slons(:)
  real(4) :: rnlon_r4, sums_f, sumn_f, polnu_r4, polnv_r4, polsu_r4, polsv_r4
  real(8) :: rnlon_r8, sums_d, sumn_d

  integer :: pass_base, pass_end, iens, g, offset, l, ii, jj, i_blk, j_blk, id_sst
  integer(kind=4) :: starts(4), counts(4), pe_layout(2)
  integer :: nlvl2d, nlvl3d_small, nlvl3d
  real(kind=8) :: tb1, tb2, te1, te2, te3, tb4, te4, tb5, te5, times(5), walltime(5)
  integer, parameter :: TAG_Q2T = 100, TAG_UV = 200

  if (nxpe <= 0 .or. nype <= 0 .or. npe /= nxpe * nype) then
    call die(myname_, 'NPE inconsistent with NxPE * NyPE', npe)
  endif

  nfiles_per_ens = size(filenames, 1)
  ens_count      = size(xx)
  if (size(filenames, 2) < ens_count) then
    call die(myname_, 'filenames second dimension smaller than size(xx)', size(filenames, 2))
  endif

  times(:) = 0.0_8; walltime(:) = 0.0_8
  tb5 = MPI_Wtime(); tb1 = tb5

  ! 1. Node-interleaved rank ordering (spread_comm) so member groups & readers spread across all nodes
  call MPI_Comm_split_type(gsi_mpi_comm_world, MPI_COMM_TYPE_SHARED, 0, MPI_INFO_NULL, node_comm, ierr)
  call MPI_Comm_rank(node_comm, local_rank, ierr)
  is_node_leader = merge(1, 0, local_rank == 0)
  call MPI_Allreduce(is_node_leader, total_nodes, 1, MPI_INTEGER, MPI_SUM, gsi_mpi_comm_world, ierr)
  call MPI_Comm_free(node_comm, ierr)

  batch_size = max(1, total_nodes) * 3

  call MPI_Comm_split(gsi_mpi_comm_world, 0, local_rank, spread_comm, ierr)
  call MPI_Comm_rank(spread_comm, spread_mype, ierr)
  allocate(spread_to_world(0:npe-1))
  call MPI_Allgather(mype, 1, MPI_INTEGER, spread_to_world, 1, MPI_INTEGER, spread_comm, ierr)

  ! 2. Build candidate variable list from xx(1) (skipping 'sst')
  n_cand_vars = 0
  do j = 1, xx(1)%n2d
    if (trim(xx(1)%r2(j)%shortname) == 'sst') cycle
    n_cand_vars = n_cand_vars + 1
  enddo
  n_cand_vars = n_cand_vars + xx(1)%n3d

  allocate(cand_gsi_names(n_cand_vars), cand_file_names(n_cand_vars))
  allocate(cand_is_2d(n_cand_vars), cand_true_idx(n_cand_vars))
  allocate(cand_fileid(n_cand_vars), cand_nlev(n_cand_vars), cand_xtype(n_cand_vars))

  i = 0
  do j = 1, xx(1)%n2d
    if (trim(xx(1)%r2(j)%shortname) == 'sst') cycle
    i = i + 1
    cand_gsi_names(i)  = trim(xx(1)%r2(j)%shortname)
    cand_file_names(i) = gfs_varname_(cand_gsi_names(i))
    cand_is_2d(i)      = 1
    cand_true_idx(i)   = j
  enddo
  do j = 1, xx(1)%n3d
    i = i + 1
    cand_gsi_names(i)  = trim(xx(1)%r3(j)%shortname)
    cand_file_names(i) = gfs_varname_(cand_gsi_names(i))
    cand_is_2d(i)      = 0
    cand_true_idx(i)   = j
  enddo

  ! 3. Rank 0 discovers which of the nfiles_per_ens files contains each variable, its levels, & type
  cand_fileid(:) = 0; cand_nlev(:) = 0; cand_xtype(:) = 0
  if (spread_mype == 0) then
    do f = 1, nfiles_per_ens
      call check(nf90_open(trim(filenames(f, 1)), nf90_nowrite, ncid))
      do i = 1, n_cand_vars
        if (cand_fileid(i) > 0) cycle  ! Already located in an earlier file
        iret = nf90_inq_varid(ncid, trim(cand_file_names(i)), var_id)
        if (iret == nf90_noerr) then
          cand_fileid(i) = f
          call check(nf90_inquire_variable(ncid, var_id, xtype=xtype, ndims=ndim, dimids=dimids))
          cand_xtype(i) = xtype
          if (ndim == 4) then
            call check(nf90_inquire_dimension(ncid, dimids(3), len=dimlen))
            cand_nlev(i) = dimlen
          elseif (ndim == 3) then
            call check(nf90_inquire_dimension(ncid, dimids(3), len=dimlen))
            ! (x, y, time=1) -> 2D; (x, y, z>1) -> 3D
            cand_nlev(i) = merge(1, dimlen, dimlen == 1)
          else
            cand_nlev(i) = 1
          endif
        endif
      enddo
      call check(nf90_close(ncid))
    enddo
  endif

  call MPI_Bcast(cand_fileid, n_cand_vars, MPI_INTEGER, 0, spread_comm, ierr)
  call MPI_Bcast(cand_nlev,   n_cand_vars, MPI_INTEGER, 0, spread_comm, ierr)
  call MPI_Bcast(cand_xtype,  n_cand_vars, MPI_INTEGER, 0, spread_comm, ierr)
  call MPI_Comm_free(spread_comm, ierr)

  ! Filter to found variables (or abort if a required variable is missing; zero unmapped 2D vars like stl/sti)
  nvars = count(cand_fileid > 0)
  if (nvars == 0) call die(myname_, 'No matching ensemble variables found in input files', nfiles_per_ens)

  ! Zero any 2D bundle fields not present in the files (e.g. sst, stl, sti)
  do j = 1, n_cand_vars
    if (cand_fileid(j) == 0) then
      if (mype == 0) write(6,'(a,a,a)') myname_, ': skipping & zeroing missing field ', trim(cand_gsi_names(j))
      if (cand_is_2d(j) == 1) then
        do iens = 1, ens_count
          xx(iens)%r2(cand_true_idx(j))%q(:,:) = 0.0_r_kind
        enddo
      else
        call die(myname_, 'Required 3D variable missing from ensemble files: '//trim(cand_file_names(j)), 48)
      endif
    endif
  enddo

  ! Group variables by file index (1..nfiles_per_ens) for clean sequential file grouping
  allocate(bundle_vars(nvars), varnames(nvars), bundle_is_2d(nvars), bundle_true_idx(nvars))
  allocate(var_fileid(nvars), nlevpervar(nvars), nc_vartype(nvars), VarToVarMap(nvars))

  v = 0
  do f = 1, nfiles_per_ens
    do i = 1, n_cand_vars
      if (cand_fileid(i) == f) then
        v = v + 1
        bundle_vars(v)     = cand_gsi_names(i)
        varnames(v)        = cand_file_names(i)
        bundle_is_2d(v)    = cand_is_2d(i)
        bundle_true_idx(v) = cand_true_idx(i)
        var_fileid(v)      = f
        nlevpervar(v)      = cand_nlev(i)
        nc_vartype(v)      = cand_xtype(i)
        VarToVarMap(v)     = v
      endif
    enddo
  enddo
  deallocate(cand_gsi_names, cand_file_names, cand_is_2d, cand_true_idx, cand_fileid, cand_nlev, cand_xtype)

  ! 4. Choose number of concurrent member reader groups (n_groups)
  nlvl2d = 0; nlvl3d_small = 0; nlvl3d = 0
  do v = 1, nvars
    if (nlevpervar(v) > 10) then
      nlvl3d = nlvl3d + 1
    elseif (nlevpervar(v) > 1) then
      nlvl3d_small = nlvl3d_small + nlevpervar(v)
    else
      nlvl2d = nlvl2d + 1
    endif
  enddo
  min_ranks_per_member = nlvl2d + nlvl3d_small + nlvl3d

  ! Aim for ~32-48 ranks per member group (e.g., 8 concurrent members x 48 ranks on 384 PEs)
  ! while never exceeding ens_count or dropping below min_ranks_per_member.
  target_groups = max(1, min(ens_count, npe / max(min_ranks_per_member, nlvl2d + nlvl3d_small + 4 * max(1, nlvl3d))))
  ! Also allow up to 8-10 groups if 3 ranks per 3D var fits (e.g., 1 + 3*10 = 31 ranks/group -> up to 10-12 groups)
  if (target_groups < min(8, ens_count) .and. npe / min(8, ens_count) >= nlvl2d + nlvl3d_small + 3 * max(1, nlvl3d)) then
    target_groups = min(8, ens_count)
  endif
  n_groups = max(1, min(ens_count, target_groups))
  ranks_per_group = npe / n_groups

  my_group      = spread_mype / ranks_per_group   ! 0 .. n_groups-1 (or >= n_groups for remainder ranks)
  my_group_rank = modulo(spread_mype, ranks_per_group)

  ! 5. Compute intra-group work distribution identically on all ranks (no MPI needed!)
  allocate(grp_fileid(ranks_per_group), grp_varname(ranks_per_group))
  allocate(grp_lvlbegin(ranks_per_group), grp_lvlend(ranks_per_group), grp_nlev(0:ranks_per_group-1))

  call distribute_io_work(ranks_per_group, nvars, varnames, int(nlevpervar), var_fileid, &
                          grp_fileid, grp_varname, grp_lvlbegin, grp_lvlend, grp_nlev)

  ntotallev_one = sum(nlevpervar)
  allocate(BaseLevelToGroupRank(ntotallev_one), BaseLevelToVar(ntotallev_one), BaseLevelToLev(ntotallev_one))

  l = 1
  do i = 0, ranks_per_group - 1
    do k = 1, grp_nlev(i)
      BaseLevelToGroupRank(l) = i
      l = l + 1
    enddo
  enddo

  l = 1
  do v = 1, nvars
    do k = 1, nlevpervar(v)
      BaseLevelToVar(l) = v
      BaseLevelToLev(l) = nlevpervar(v) - k + 1  ! Vertical flip for GSI bottom-to-top convention
      l = l + 1
    enddo
  enddo

  ! Extract this rank's assignment within its member group
  if (my_group < n_groups) then
    mype_fileid  = grp_fileid(my_group_rank + 1)
    mype_varname = grp_varname(my_group_rank + 1)
    mype_lbegin  = grp_lvlbegin(my_group_rank + 1)
    mype_lend    = grp_lvlend(my_group_rank + 1)
    mype_nlev    = grp_nlev(my_group_rank)
  else
    mype_fileid  = 0
    mype_varname = ""
    mype_lbegin  = 0
    mype_lend    = -1
    mype_nlev    = 0
  endif
  deallocate(grp_fileid, grp_varname, grp_lvlbegin, grp_lvlend, grp_nlev)

  mype_vartype = -1
  if (mype_fileid > 0) then
    do v = 1, nvars
      if (var_fileid(v) == mype_fileid .and. trim(varnames(v)) == trim(adjustl(mype_varname))) then
        mype_vartype = nc_vartype(v)
        exit
      endif
    enddo
  endif

  ! 6. Precompute exact level-aligned world-rank partners for T<->Q and U<->V within my_group!
  file_idx_t = 0; file_idx_q = 0; file_idx_u = 0; file_idx_v = 0
  do v = 1, nvars
    select case (trim(varnames(v)))
    case ('tmp');  file_idx_t = v
    case ('spfh'); file_idx_q = v
    case ('ugrd'); file_idx_u = v
    case ('vgrd'); file_idx_v = v
    end select
  enddo

  partner_tq_world = MPI_PROC_NULL
  partner_uv_world = MPI_PROC_NULL
  if (mype_fileid > 0) then
    if (trim(mype_varname) == 'tmp' .and. file_idx_q > 0) then
      l_counter = sum(nlevpervar(1:file_idx_q-1)) + mype_lbegin
      partner_tq_world = spread_to_world(my_group * ranks_per_group + BaseLevelToGroupRank(l_counter))
    elseif (trim(mype_varname) == 'spfh' .and. file_idx_t > 0) then
      l_counter = sum(nlevpervar(1:file_idx_t-1)) + mype_lbegin
      partner_tq_world = spread_to_world(my_group * ranks_per_group + BaseLevelToGroupRank(l_counter))
    elseif (trim(mype_varname) == 'ugrd' .and. file_idx_v > 0) then
      l_counter = sum(nlevpervar(1:file_idx_v-1)) + mype_lbegin
      partner_uv_world = spread_to_world(my_group * ranks_per_group + BaseLevelToGroupRank(l_counter))
    elseif (trim(mype_varname) == 'vgrd' .and. file_idx_u > 0) then
      l_counter = sum(nlevpervar(1:file_idx_u-1)) + mype_lbegin
      partner_uv_world = spread_to_world(my_group * ranks_per_group + BaseLevelToGroupRank(l_counter))
    endif
  endif

  ! 7. Pre-allocate all read, transpose, and partner exchange workspaces ONCE
  allocate(clons(sgrid%nlon), slons(sgrid%nlon))
  call compute_loncs_nc_(sgrid%nlon, clons, slons)

  if (mype_fileid > 0) then
    if (mype_vartype == NF90_FLOAT .or. (mype_vartype == NF90_DOUBLE .and. r_kind == c_float)) then
      allocate(d4r4(sgrid%nlon, sgrid%nlat-2, mype_lbegin:mype_lend))
      allocate(d4r4_t(0:sgrid%nlat+1, 0:sgrid%nlon+1, mype_lbegin:mype_lend))
      if (trim(mype_varname) == 'tmp' .and. partner_tq_world /= MPI_PROC_NULL) then
        allocate(q_chunk_r4(sgrid%nlon, sgrid%nlat-2, mype_lbegin:mype_lend))
      endif
      if (partner_uv_world /= MPI_PROC_NULL) then
        allocate(uv_send_r4(sgrid%nlon, 2 * mype_nlev))
        allocate(uv_recv_r4(sgrid%nlon, 2 * mype_nlev))
      endif
    elseif (mype_vartype == NF90_DOUBLE .and. r_kind == c_double) then
      allocate(d4r8(sgrid%nlon, sgrid%nlat-2, mype_lbegin:mype_lend))
      allocate(d4r8_t(0:sgrid%nlat+1, 0:sgrid%nlon+1, mype_lbegin:mype_lend))
    endif
  endif

  allocate(PassLevelToMember(n_groups * ntotallev_one))
  allocate(PassLevelToProc(n_groups * ntotallev_one))
  allocate(PassLevelToVar(n_groups * ntotallev_one))
  allocate(PassLevelToLev(n_groups * ntotallev_one))

  pe_layout = [nxpe, nype]
  call TwoPhaseScatter_init(tpds, sgrid, npe, pe_layout, batch_size, halo_width=1)

  te1 = MPI_Wtime()
  times(1) = te1 - tb1

  ! ====================================================================================
  ! 8. OUTER MULTI-MEMBER PASS LOOP (e.g., 5 passes of 8 concurrent members for n_ens=40)
  ! ====================================================================================
  do pass_base = 1, ens_count, n_groups
    pass_end = min(pass_base + n_groups - 1, ens_count)
    n_active_in_pass = pass_end - pass_base + 1

    ! Active reader ranks read their assigned member's file via serial NF90_NOWRITE
    if (mype_fileid > 0 .and. my_group < n_active_in_pass) then
      iens = pass_base + my_group
      tb2 = MPI_Wtime()

      call check(nf90_open(trim(filenames(mype_fileid, iens)), nf90_nowrite, ncid))
      call check(nf90_inq_varid(ncid, trim(adjustl(mype_varname)), var_id))

      starts = [1, 1, mype_lbegin, 1]
      counts = [sgrid%nlon, sgrid%nlat-2, mype_nlev, 1]

      if (mype_vartype == NF90_FLOAT .or. (mype_vartype == NF90_DOUBLE .and. r_kind == c_float)) then
        call check(nf90_get_var(ncid, var_id, d4r4(:,:,mype_lbegin:mype_lend), start=starts, count=counts))
      else
        call check(nf90_get_var(ncid, var_id, d4r8(:,:,mype_lbegin:mype_lend), start=starts, count=counts))
      endif
      call check(nf90_close(ncid))

      te2 = MPI_Wtime()
      times(2) = times(2) + (te2 - tb2)

      ! --- Pre-scatter physics, cache-blocked OpenMP transpose, poles, & halos ---
      if (mype_vartype == NF90_FLOAT) then
        if (trim(mype_varname) == 'pressfc') then
          !$omp parallel workshare
          d4r4(:,:,mype_lbegin:mype_lend) = d4r4(:,:,mype_lbegin:mype_lend) * Pa_to_cb
          !$omp end parallel workshare
        endif

        ! Pairwise T <-> Q exchange for virtual temperature (bit-for-bit identical)
        if (partner_tq_world /= MPI_PROC_NULL) then
          if (trim(mype_varname) == 'tmp') then
            call MPI_Recv(q_chunk_r4, size(q_chunk_r4), MPI_REAL, partner_tq_world, TAG_Q2T, &
                          gsi_mpi_comm_world, MPI_STATUS_IGNORE, ierr)
            !$omp parallel do schedule(static) private(k, j, i)
            do k = mype_lbegin, mype_lend
              do j = 1, sgrid%nlat - 2
                do i = 1, sgrid%nlon
                  d4r4(i,j,k) = d4r4(i,j,k) * (1.0_4 + real(fv, 4) * max(0.0_4, q_chunk_r4(i,j,k)))
                enddo
              enddo
            enddo
            !$omp end parallel do
          elseif (trim(mype_varname) == 'spfh') then
            call MPI_Send(d4r4(:,:,mype_lbegin:mype_lend), size(d4r4), MPI_REAL, partner_tq_world, TAG_Q2T, &
                          gsi_mpi_comm_world, ierr)
          endif
        endif

        ! Cache-blocked OpenMP transpose + N->S latitude flip
        !$omp parallel do collapse(2) schedule(static) private(k, j_blk, i_blk, j, i)
        do k = mype_lbegin, mype_lend
          do j_blk = 1, sgrid%nlat - 2, TILE_B
            do i_blk = 1, sgrid%nlon, TILE_B
              do j = j_blk, min(j_blk + TILE_B - 1, sgrid%nlat - 2)
                do i = i_blk, min(i_blk + TILE_B - 1, sgrid%nlon)
                  d4r4_t(sgrid%nlat - j, i, k) = d4r4(i, j, k)
                enddo
              enddo
            enddo
          enddo
        enddo
        !$omp end parallel do

        if (partner_uv_world == MPI_PROC_NULL) then
          ! Scalar poles & halos (bit-for-bit identical sequential sum over longitude per level k)
          rnlon_r4 = 1.0_4 / real(sgrid%nlon, 4)
          !$omp parallel do schedule(static) private(k, j, sums_f, sumn_f)
          do k = mype_lbegin, mype_lend
            sums_f = sum(d4r4(:, sgrid%nlat-2, k)) * rnlon_r4
            sumn_f = sum(d4r4(:,            1, k)) * rnlon_r4
            do j = 1, sgrid%nlon
              d4r4_t(         1, j, k) = sums_f
              d4r4_t(sgrid%nlat, j, k) = sumn_f
            enddo
            d4r4_t(:,            0, k) = d4r4_t(:, sgrid%nlon, k)
            d4r4_t(:, sgrid%nlon+1, k) = d4r4_t(:,          1, k)
            d4r4_t(           0, :, k) = d4r4_t(         1, :, k)
            d4r4_t(sgrid%nlat+1, :, k) = d4r4_t(sgrid%nlat, :, k)
          enddo
          !$omp end parallel do
        else
          ! Pairwise U <-> V pole row exchange (replaces 4 x 76-rank MPI_Allreduces with 1 Sendrecv!)
          do k = mype_lbegin, mype_lend
            ii = k - mype_lbegin + 1
            uv_send_r4(:, 2*ii - 1) = d4r4(:,            1, k)  ! North row
            uv_send_r4(:, 2*ii    ) = d4r4(:, sgrid%nlat-2, k)  ! South row
          enddo

          call MPI_Sendrecv(uv_send_r4, size(uv_send_r4), MPI_REAL, partner_uv_world, TAG_UV, &
                            uv_recv_r4, size(uv_recv_r4), MPI_REAL, partner_uv_world, TAG_UV, &
                            gsi_mpi_comm_world, MPI_STATUS_IGNORE, ierr)

          rnlon_r4 = 1.0_4 / real(sgrid%nlon, 4)
          !$omp parallel do schedule(static) private(k, ii, j, polnu_r4, polnv_r4, polsu_r4, polsv_r4)
          do k = mype_lbegin, mype_lend
            ii = k - mype_lbegin + 1
            polnu_r4 = 0.0_4; polnv_r4 = 0.0_4
            polsu_r4 = 0.0_4; polsv_r4 = 0.0_4

            if (trim(mype_varname) == 'ugrd') then
              ! uv_send = U, uv_recv = V (exact baseline accumulation order!)
              do j = 1, sgrid%nlon
                polnu_r4 = polnu_r4 + uv_send_r4(j, 2*ii-1)*clons(j) - uv_recv_r4(j, 2*ii-1)*slons(j)
                polnv_r4 = polnv_r4 + uv_send_r4(j, 2*ii-1)*slons(j) + uv_recv_r4(j, 2*ii-1)*clons(j)
                polsu_r4 = polsu_r4 + uv_send_r4(j, 2*ii  )*clons(j) + uv_recv_r4(j, 2*ii  )*slons(j)
                polsv_r4 = polsv_r4 + uv_send_r4(j, 2*ii  )*slons(j) - uv_recv_r4(j, 2*ii  )*clons(j)
              enddo
              polnu_r4 = polnu_r4 * rnlon_r4; polnv_r4 = polnv_r4 * rnlon_r4
              polsu_r4 = polsu_r4 * rnlon_r4; polsv_r4 = polsv_r4 * rnlon_r4
              do j = 1, sgrid%nlon
                d4r4_t(sgrid%nlat, j, k) = polnu_r4*clons(j) + polnv_r4*slons(j)
                d4r4_t(         1, j, k) = polsu_r4*clons(j) + polsv_r4*slons(j)
              enddo
            else  ! 'vgrd': uv_recv = U, uv_send = V
              do j = 1, sgrid%nlon
                polnu_r4 = polnu_r4 + uv_recv_r4(j, 2*ii-1)*clons(j) - uv_send_r4(j, 2*ii-1)*slons(j)
                polnv_r4 = polnv_r4 + uv_recv_r4(j, 2*ii-1)*slons(j) + uv_send_r4(j, 2*ii-1)*clons(j)
                polsu_r4 = polsu_r4 + uv_recv_r4(j, 2*ii  )*clons(j) + uv_send_r4(j, 2*ii  )*slons(j)
                polsv_r4 = polsv_r4 + uv_recv_r4(j, 2*ii  )*slons(j) - uv_send_r4(j, 2*ii  )*clons(j)
              enddo
              polnu_r4 = polnu_r4 * rnlon_r4; polnv_r4 = polnv_r4 * rnlon_r4
              polsu_r4 = polsu_r4 * rnlon_r4; polsv_r4 = polsv_r4 * rnlon_r4
              do j = 1, sgrid%nlon
                d4r4_t(sgrid%nlat, j, k) = -polnu_r4*slons(j) + polnv_r4*clons(j)
                d4r4_t(         1, j, k) =  polsu_r4*slons(j) - polsv_r4*clons(j)
              enddo
            endif

            ! Periodic E/W wraps & N/S outward halo copies
            d4r4_t(:,            0, k) = d4r4_t(:, sgrid%nlon, k)
            d4r4_t(:, sgrid%nlon+1, k) = d4r4_t(:,          1, k)
            d4r4_t(           0, :, k) = d4r4_t(         1, :, k)
            d4r4_t(sgrid%nlat+1, :, k) = d4r4_t(sgrid%nlat, :, k)
          enddo
          !$omp end parallel do
        endif
      endif

      te3 = MPI_Wtime()
      times(3) = times(3) + (te3 - te2)
    endif

    ! Build combined slab maps for all n_active_in_pass members in this pass
    ! Interleave by level across active member groups so all groups send concurrently in every batch!
    ntotallev_pass = n_active_in_pass * ntotallev_one
    l = 0
    do k = 1, ntotallev_one
      do g = 0, n_active_in_pass - 1
        l = l + 1
        PassLevelToMember(l) = g + 1
        PassLevelToProc(l)   = spread_to_world(g * ranks_per_group + BaseLevelToGroupRank(k))
        PassLevelToVar(l)    = BaseLevelToVar(k)
        PassLevelToLev(l)    = BaseLevelToLev(k)
      enddo
    enddo

    ! Scatter all n_active_in_pass ensemble members in one double-buffered run!
    ! Note: No MPI_Barrier needed before scatter; MPI_Iscatterv synchronizes naturally per batch.
    tb4 = MPI_Wtime()
    if (mype == 0) write(*,'("Scatter ensemble members ",I0," to ",I0)') pass_base, pass_end
    call TwoPhaseScatter_run_multi(tpds, sgrid, xx(pass_base:pass_end), mype_lbegin, ntotallev_pass, &
                                   batch_size, PassLevelToMember(1:ntotallev_pass), &
                                   PassLevelToProc(1:ntotallev_pass), PassLevelToVar(1:ntotallev_pass), &
                                   PassLevelToLev(1:ntotallev_pass), VarToVarMap, nc_vartype, &
                                   bundle_is_2d, bundle_true_idx, d4r4_t, d4r8_t)
    te4 = MPI_Wtime()
    times(4) = times(4) + (te4 - tb4)
  enddo

  ! Zero 'sst' if present in xx
  id_sst = 0
  do j = 1, xx(1)%n2d
    if (trim(xx(1)%r2(j)%shortname) == 'sst') id_sst = j
  enddo
  if (id_sst > 0) then
    do iens = 1, ens_count
      !$omp parallel workshare
      xx(iens)%r2(id_sst)%q(:,:) = 0.0_r_kind
      !$omp end parallel workshare
    enddo
  endif

  call TwoPhaseScatter_delete(tpds)
  if (allocated(d4r4))       deallocate(d4r4)
  if (allocated(d4r4_t))     deallocate(d4r4_t)
  if (allocated(d4r8))       deallocate(d4r8)
  if (allocated(d4r8_t))     deallocate(d4r8_t)
  if (allocated(q_chunk_r4)) deallocate(q_chunk_r4)
  if (allocated(uv_send_r4)) deallocate(uv_send_r4, uv_recv_r4)
  deallocate(clons, slons, spread_to_world)
  deallocate(bundle_vars, varnames, bundle_is_2d, bundle_true_idx, var_fileid, nlevpervar, nc_vartype, VarToVarMap)
  deallocate(BaseLevelToGroupRank, BaseLevelToVar, BaseLevelToLev)
  deallocate(PassLevelToMember, PassLevelToProc, PassLevelToVar, PassLevelToLev)

  te5 = MPI_Wtime()
  times(5) = te5 - tb5
  call MPI_Reduce(times, walltime, size(times), MPI_DOUBLE_PRECISION, MPI_MAX, 0, gsi_mpi_comm_world, ierr)
  if (mype == 0) write(*,'(A,6F12.6)') 'read_gfsens_new_: Walltime ', walltime, sum(walltime(1:4))

  contains

  !---------------------------------------------------------------------------
  ! Return the GFS file variable name corresponding to a GSI control variable name.
  ! GFS NetCDF4 gaussian grid ensemble files use standard NCEP variable names.
  function gfs_varname_(gsiname) result(gfsname)
     character(len=*), intent(in) :: gsiname
     character(len=32) :: gfsname
     select case(trim(adjustl(gsiname)))
     case('sf')   ; gfsname = 'ugrd'    ! zonal wind -> stream function slot (uv_hyb_ens)
     case('vp')   ; gfsname = 'vgrd'    ! meridional wind -> vel. potential slot (uv_hyb_ens)
     case('u')    ; gfsname = 'ugrd'
     case('v')    ; gfsname = 'vgrd'
     case('t')    ; gfsname = 'tmp'     ! temperature
     case('tv')   ; gfsname = 'tmp'     ! virtual temperature (file has T, GSI converts)
     case('q')    ; gfsname = 'spfh'    ! specific humidity
     case('oz')   ; gfsname = 'o3mr'    ! ozone mixing ratio
     case('cw')   ; gfsname = 'clwmr'  ! cloud liquid water
     case('ql')   ; gfsname = 'clwmr'  ! cloud liquid water
     case('qi')   ; gfsname = 'icmr'   ! cloud ice
     case('qr')   ; gfsname = 'rwmr'   ! rain water
     case('qs')   ; gfsname = 'snmr'   ! snow
     case('qg')   ; gfsname = 'grle'   ! graupel
     case('ps')   ; gfsname = 'pressfc' ! surface pressure
     case default ; gfsname = trim(gsiname)
     end select
  end function gfs_varname_

  subroutine check(status)
!    use netcdf
    integer, intent ( in) :: status
    integer :: ierr

    if(status /= nf90_noerr) then
      print *, trim(nf90_strerror(status))
      call MPI_Abort(MPI_COMM_WORLD,2,ierr)
    end if
  end subroutine check

  subroutine distribute_io_work(npes, total_vars, var_names_in, var_nz_in, var_fileid_in, &
                                out_fileid, out_varname, out_lvlbegin, out_lvlend, out_nlev)
    implicit none

    ! --- Inputs ---
    integer, intent(in) :: npes, total_vars
    character(len=*), intent(in) :: var_names_in(total_vars)
    integer, intent(in) :: var_nz_in(total_vars)
    integer, intent(in) :: var_fileid_in(total_vars)

    ! --- Outputs ---
    ! Sized exactly to the number of MPI ranks (1 to npes)
    integer, intent(out) :: out_fileid(npes)
    character(len=72), intent(out) :: out_varname(npes)
    integer, intent(out) :: out_lvlbegin(npes)
    integer, intent(out) :: out_lvlend(npes)
    integer, intent(out) :: out_nlev(0:npes-1)

    ! --- Locals ---
    integer :: nlvl2d, nlvl3d, nlvl3d_small, nlvlcore
    integer, allocatable :: nlvl3d_list(:)
    integer :: i, k, nn, n3d, nz, mynlvl3d

    ! Initialize outputs to handle ranks that receive no work
    out_fileid = 0
    out_varname = ""
    out_lvlbegin = 0
    out_lvlend = 0
    out_nlev = 0

    ! Count levels and categorize variables
    nlvl2d = 0; nlvl3d = 0; nlvl3d_small = 0
    do i = 1, total_vars
      if (var_nz_in(i) > 1) then
        if (var_nz_in(i) <= 10) then
          nlvl3d_small = nlvl3d_small + var_nz_in(i)
        else
          nlvl3d = nlvl3d + 1
        endif
      else
        nlvl2d = nlvl2d + 1
      endif
    enddo

    ! Calculate cores per large 3D field
    if (nlvl3d > 0) then
      allocate(nlvl3d_list(nlvl3d))
      nlvlcore = (npes - nlvl2d - nlvl3d_small) / nlvl3d
      nlvl3d_list = nlvlcore

      ! Intentionally do NOT distribute the remainder cores. 
      ! By leaving the remainder cores completely idle, we guarantee 
      ! that every large 3D variable chunk perfectly aligns, allowing 
      ! safe point-to-point MPI transfers between variables.
      !nlvlcore = (npes - nlvl2d - nlvl3d_small) - (nlvl3d * nlvlcore)
      !if (nlvlcore > 0) then
      !  do k = 1, nlvlcore
      !    nlvl3d_list(k) = nlvl3d_list(k) + 1
      !  enddo
      !endif
    endif

    ! Assign levels to ranks
    nn = 0; n3d = 0
    do i = 1, total_vars
      nz = var_nz_in(i)
      if (nz > 10) then
        ! Distributed large 3D field
        n3d = n3d + 1
        mynlvl3d = min(nlvl3d_list(n3d), nz)
        nlvlcore = nz / mynlvl3d

        do k = 1, mynlvl3d
          nn = nn + 1
          if (nn > npes) exit

          out_varname(nn) = trim(var_names_in(i))
          out_fileid(nn)  = var_fileid_in(i)

          if (k == 1) then
            out_lvlbegin(nn) = 1
          else
            out_lvlbegin(nn) = out_lvlend(nn-1) + 1
          endif

          out_lvlend(nn) = out_lvlbegin(nn) + nlvlcore - 1
          if (k <= (nz - nlvlcore * mynlvl3d)) out_lvlend(nn) = out_lvlend(nn) + 1
        enddo
      else
        ! 2D field or small 3D field (assigned 1 level per rank)
        do k = 1, nz
          nn = nn + 1
          if (nn > npes) exit
          out_varname(nn) = trim(var_names_in(i))
          out_fileid(nn)  = var_fileid_in(i)
          out_lvlbegin(nn) = k
          out_lvlend(nn)   = k
        enddo
      endif
    enddo

    ! Calculate final array of level counts assigned to each rank (0-indexed for JEDI standard)
    do k = 1, npes
      if (out_lvlend(k) > 0 .and. out_lvlbegin(k) > 0) then
        out_nlev(k-1) = out_lvlend(k) - out_lvlbegin(k) + 1
      endif
    enddo

    !if(mype==0) then
    !  write(6,'(2a5,2x,a45,2a10)') "core","fid","varname","lvlbegin","lvlend"
    !  do k=1,npes
    !     write(6,'(2I5,2x,a45,2I10)') k,out_fileid(k),trim(out_varname(k)),out_lvlbegin(k),out_lvlend(k)
    !  enddo
    !  write(6,*) "======================================================================="
    !endif

    if (allocated(nlvl3d_list)) deallocate(nlvl3d_list)

  end subroutine distribute_io_work

  ! Compute cos and sin of GFS Gaussian grid longitudes (uniformly spaced).
  ! GFS Gaussian grids have nlon equally spaced longitudes starting at 0 deg:
  !   lon(j) = (j-1) * 360 / nlon  degrees  =>  radians = (j-1) * 2*pi / nlon
  ! This is consistent with the clons/slons used in fillpoles_v_ (cplr_gfs_ensmod.f90).
  subroutine compute_loncs_nc_(nlon, clons, slons)
     use constants, only: pi
     implicit none
     integer, intent(in)  :: nlon
     real(4), intent(out) :: clons(nlon), slons(nlon)
     integer :: j
     real(4) :: dlon
     dlon = real(2.0_8 * pi, 4) / real(nlon, 4)
     do j = 1, nlon
        clons(j) = cos(real(j-1) * dlon)
        slons(j) = sin(real(j-1) * dlon)
     enddo
  end subroutine compute_loncs_nc_

end subroutine read_gfsens_multimember_

subroutine read_gfsens_(sgrid, xx, filename, npe, mype, root, nreaders)
!$$$ subprogram documentation block
!                .      .    .                                       .
! subprogram:    read_gfsens_   read GFS ensemble members from NetCDF4 files
!   prgmmr: todling          org: np22                date: 2024-01-01
!
! abstract: Read GFS gaussian grid ensemble members from NetCDF4 files and
!           scatter them to all MPI tasks.  Based on read_geosens_ from
!           m_read_geosens.f90.
!
!   input argument list:
!     sgrid    - sub2grid communication information
!     filename - array of filenames (one per ensemble member)
!     npe      - total number of MPI tasks
!     mype     - this task's MPI rank
!     root     - root MPI task
!     nreaders - (optional) number of parallel readers; default npe/2
!
!   output argument list:
!     xx       - array of gsi_bundle (one per ensemble member)
!
!$$$
  use m_nc_GFSens, only: nc_GFSens_vars_set
  use m_nc_GFSens, only: nc_GFSens_vars
  use m_nc_GFSens, only: nc_GFSens_read
  use m_nc_GFSens, only: nc_GFSens_vars_final

  implicit none

  type(sub2grid_info), intent(in)    :: sgrid
  type(gsi_bundle),    intent(inout) :: xx(:)
  character(len=*),    intent(in)    :: filename(:)
  integer,             intent(in)    :: npe, mype, root
  integer, optional,   intent(in)    :: nreaders

  character(len=*), parameter :: myname_ = myname//'::read_gfsens_'
  integer :: i, iret, numcases, nreaders_
  integer :: mm1, nsig1, ii, ns, nskip
  type(nc_GFSens_vars) :: evars

  real(r_kind), allocatable, dimension(:,:) :: z4all
  integer, allocatable :: nprocs(:)

  if (present(nreaders)) then
     nreaders_ = nreaders
  else
     nreaders_ = max(1, npe/2)
  endif
  numcases = size(filename)
  nsig1 = nsig + 1

  nlat_g = sgrid%nlat
  nlon_g = sgrid%nlon
  iglobal = sgrid%iglobal

  call nc_GFSens_vars_set(cvars2d, cvars3d, evars)
  call init_()

  mm1 = mype + 1

  allocate(z4all(iglobal, nsig1o))

  if (nreaders_ > npe) nreaders_ = 1
  if (mod(npe, nreaders_) /= 0) then
     call die(myname_, ': nreaders must divide npe evenly', 99)
  endif
  nskip = 1
  allocate(nprocs(nreaders_))
  do ii = 1, nreaders_
     nprocs(ii) = (ii-1)*npe/nreaders_
  enddo
  ii = 0; ns = 1
  do while (ns <= numcases)
     do ii = 1, nreaders_, nskip
        if (ns <= numcases) then
           call read_(ns, nprocs(ii))
        endif
        ns = ns + 1
     enddo
     call mpi_barrier(gsi_mpi_comm_world, iret)
     ns = ns - nreaders_/nskip
     do ii = 1, nreaders_, nskip
        if (ns <= numcases) then
           call scatter_(sgrid, ns, nprocs(ii))
        endif
        ns = ns + 1
     enddo
     call mpi_barrier(gsi_mpi_comm_world, iret)
  enddo
  deallocate(nprocs)
  deallocate(z4all)

  call mpi_barrier(gsi_mpi_comm_world, iret)
  call final_()

  return

contains

  subroutine init_()
    integer :: kchk, n

    allocate(spec_send(npe), disp_spec(npe))

    ! nsig1o: total number of 2D slices (nc3d vars * nsig levels + nc2d vars).
    ! The max(0,...) guards against nc3d/nc2d being uninitialized, zero, or negative.
    nsig1o = (nsig*max(0,nc3d)) + max(0,nc2d)
    if (mod(nsig1o, npe) == 0) then
       kchk = npe
    else
       kchk = mod(nsig1o, npe)
    endif

    do n = 1, npe
       if (n <= kchk) then
          spec_send(n) = iglobal*nsig1o
       else
          spec_send(n) = iglobal*(nsig1o-1)
       endif
    enddo

    disp_spec(1) = 0
    do n = 2, npe
       disp_spec(n) = disp_spec(n-1) + spec_send(n-1)
    enddo
  end subroutine init_

  subroutine read_(n, proc1)
    implicit none
    integer, intent(in) :: n, proc1

    character(len=*), parameter :: myname__ = myname_//'::read_'
    integer :: i, j, k, ii, ke, nv, istatus

    if (mype /= proc1) return

    write(6,'(2a,1x,i5,1x,a)') myname__, ': reading file on PE= ', mype, trim(filename(n))
    ! gfspoles=.true. tells the reader that the GFS gaussian grid file has nlat-2
    ! latitude rows (no poles).  The reader expands to nlat rows and fills pole
    ! rows using the same fillpoles_s_ / fillpoles_v_ logic as cplr_gfs_ensmod.f90.
    call nc_GFSens_read(filename(n), evars, istatus, myid=mype, root=proc1, &
                        gsiset=.true., gfspoles=.true.)
    if (istatus /= 0) call die(myname__, ': failed reading ensemble member', 99)
    if (evars%nlat /= nlat_g .or. evars%nlon /= nlon_g .or. evars%nsig /= nsig) then
       print *, myname__, ': inconsistent dims (code): ', nlat_g, nlon_g, nsig
       print *, myname__, ': inconsistent dims (file): ', evars%nlat, evars%nlon, evars%nsig
       call die(myname__, ': aborting due to dimension mismatch', 999)
    endif

    ke = 0
    do nv = 1, nc3d
       do k = 1, nsig
          ii = 0
          do j = 1, nlon_g
             do i = 1, nlat_g
                ii = ii + 1
                z4all(ii, ke+k) = evars%ptr3d(i, j, k, nv)
             enddo
          enddo
       enddo
       ke = ke + nsig
    enddo

    do nv = 1, nc2d
       ii = 0
       do j = 1, nlon_g
          do i = 1, nlat_g
             ii = ii + 1
             z4all(ii, ke+1) = evars%ptr2d(i, j, nv)
          enddo
       enddo
       ke = ke + 1
    enddo

    call nc_GFSens_vars_final(evars)
    write(6,'(2a,i5)') myname__, ': done reading file on PE= ', mype
  end subroutine read_

  subroutine scatter_(sgrid_in, n, proc1)
    type(sub2grid_info), intent(in) :: sgrid_in
    integer, intent(in) :: n, proc1

    call grid2subNvar_(sgrid_in, reshape(z4all, (/nlat_g, nlon_g, nsig1o/)), xx(n), mype, proc1)
  end subroutine scatter_

  subroutine final_()
    deallocate(spec_send, disp_spec)
  end subroutine final_

end subroutine read_gfsens_

!---------------------------------------------------------------------------
subroutine grid2subNvar_(sgrid, zvec, xx, mype, proc1)
  implicit none
  type(sub2grid_info), intent(in)    :: sgrid
  real(r_kind),        intent(in)    :: zvec(:,:,:)
  type(gsi_bundle),    intent(inout) :: xx
  integer,             intent(in)    :: mype
  integer,             intent(in)    :: proc1

  character(len=*), parameter :: myname_ = myname//'::grid2subNvar_'
  real(r_kind), allocatable :: aux(:,:)
  integer :: ie, is, jj, nv, istatus

  is = 0
  ie = 0
  do nv = 1, nc3d
     call gsi_bundlegetpointer(xx, cvars3d(nv), jj, istatus)
     if (istatus == 0) then
        is = ie + 1
        ie = ie + nsig
        call grid2sub1var(sgrid, zvec(:,:,is:ie), xx%r3(jj)%q, proc1, istatus)
     endif
  enddo

  ! Allocate aux once for 2D scatter; must be global dimensions (nlat_g x nlon_g)
  ! for grid2sub1var to correctly scatter from the reading PE to all subdomains.
  if (nc2d > 0) allocate(aux(size(zvec,1), size(zvec,2)))
  do nv = 1, nc2d
     call gsi_bundlegetpointer(xx, cvars2d(nv), jj, istatus)
     if (istatus == 0) then
        ie = ie + 1
        aux = zvec(:,:,ie)
        call grid2sub1var(sgrid, aux, xx%r2(jj)%q, proc1, istatus)
     endif
  enddo
  if (nc2d > 0) deallocate(aux)

end subroutine grid2subNvar_

end module m_read_gfsens
