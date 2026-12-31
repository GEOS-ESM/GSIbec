subroutine bkerror(gradx,grady,nsubwin,nsclen,npclen,ntclen)
  use m_kinds, only: i_kind
  use control_vectors, only: control_vector
  implicit none
  type(control_vector),intent(inout) :: gradx
  type(control_vector),intent(inout) :: grady
  integer(i_kind),     intent(in)    :: nsubwin,nsclen,npclen,ntclen

  call bkerror_impl(gradx,grady,nsubwin,nsclen,npclen,ntclen,.true.)
end subroutine bkerror

subroutine bkerror_static(gradx,grady,nsubwin,nsclen,npclen,ntclen)
  use m_kinds, only: i_kind
  use control_vectors, only: control_vector
  implicit none
  type(control_vector),intent(inout) :: gradx
  type(control_vector),intent(inout) :: grady
  integer(i_kind),     intent(in)    :: nsubwin,nsclen,npclen,ntclen

  call bkerror_impl(gradx,grady,nsubwin,nsclen,npclen,ntclen,.false.)
end subroutine bkerror_static

module bkerror_ws_mod
  use m_kinds, only: i_kind
  use gsi_bundlemod, only: gsi_bundle, gsi_bundledestroy
  implicit none
  type(gsi_bundle), save :: mbundle_ws
  logical,          save :: mbundle_ws_init  = .false.
  integer(i_kind),  save :: mbundle_ws_ndim  = -1
  integer(i_kind),  save :: mbundle_ws_mvars = -1
contains
  subroutine free_bkerror_ws()
    integer(i_kind) :: istatus
    if (mbundle_ws_init) then
       call gsi_bundledestroy(mbundle_ws, istatus)
       mbundle_ws_init  = .false.
       mbundle_ws_ndim  = -1
       mbundle_ws_mvars = -1
    end if
  end subroutine free_bkerror_ws
end module bkerror_ws_mod

subroutine bkerror_cleanup()
  use bkerror_ws_mod, only: free_bkerror_ws
  implicit none
  call free_bkerror_ws()
end subroutine bkerror_cleanup

subroutine bkerror_impl(gradx,grady,nsubwin,nsclen,npclen,ntclen,copy_aens)
  use m_kinds, only: r_kind,i_kind
  use m_mpimod, only: mype
  use balmod, only: balance,tbalance
  use gridmod, only: nlat,nlon,periodic
  use berror, only: fpsproj,fut2ps
  use constants, only: zero,one
  use control_vectors, only: control_vector,assignment(=)
  use control_vectors, only: mvars,nc3d,nc2d,cvars3d,cvars2d,cvarsmd
  use gsi_bundlemod, only: gsi_bundlegetpointer,gsi_bundlemerge,gsi_bundledup
  use general_sub2grid_mod, only: general_sub2grid,general_grid2sub
  use general_commvars_mod, only: s2g_cv
  use mpeu_util, only: StrUpCase
#ifdef USE_ALL_ORIGINAL
  use berror, only: varprd
  use timermod, only: timer_ini,timer_fnl
#endif /* USE_ALL_ORIGINAL */
  use hybrid_ensemble_isotropic, only: sqrt_beta_s_mult
  use hybrid_ensemble_parameters, only: l_hyb_ens,n_ens,sqrt_beta_s, &
                                        oz_univ_static,sst_staticB
  use bkerror_ws_mod, only: mbundle_ws,mbundle_ws_init,mbundle_ws_ndim, &
                            mbundle_ws_mvars,free_bkerror_ws
  implicit none

  type(control_vector),intent(inout) :: gradx
  type(control_vector),intent(inout) :: grady
  integer(i_kind),     intent(in)    :: nsubwin,nsclen,npclen,ntclen
  logical,             intent(in)    :: copy_aens

  integer(i_kind) :: i,j,ii,k,nn,ic3,ic2,km_m,im_m,jm_m
  integer(i_kind) :: i_t,i_p,i_st,i_vp
  integer(i_kind) :: ipnts(4),istatus
  integer(i_kind) :: ipm3(max(1,nc3d)),ips3(max(1,nc3d))
  integer(i_kind) :: ipm2(max(1,nc2d)),ips2(max(1,nc2d))
  integer(i_kind) :: ipmm(max(1,mvars)),ipsm(max(1,mvars))
  logical         :: scale3d(max(1,nc3d)),scale2d(max(1,nc2d))
  real(r_kind),allocatable,dimension(:) :: workcv
  real(r_kind),pointer,dimension(:,:,:) :: p_t  =>NULL()
  real(r_kind),pointer,dimension(:,:,:) :: p_st =>NULL()
  real(r_kind),pointer,dimension(:,:,:) :: p_vp =>NULL()
  real(r_kind),pointer,dimension(:,:)   :: p_ps =>NULL()
  real(r_kind),pointer,dimension(:,:,:) :: q3_src=>NULL(),q3_dst=>NULL()
  real(r_kind),pointer,dimension(:,:)   :: q2_src=>NULL(),q2_dst=>NULL()
  real(r_kind) :: sb,b1
  logical :: dobal,fuse_beta_s

#ifdef USE_ALL_ORIGINAL
  call timer_ini('bkerror')
#endif /* USE_ALL_ORIGINAL */

  if (periodic) then
     allocate(workcv(nlat*nlon*s2g_cv%nlevs_alloc))
     do ii=1,nsubwin
        call general_sub2grid(s2g_cv,gradx%step(ii)%values,workcv)
        call general_grid2sub(s2g_cv,workcv,gradx%step(ii)%values)
     end do
     deallocate(workcv)
  endif

  call gsi_bundlegetpointer ( grady%step(1), (/'t ','sf','vp','ps'/), &
                              ipnts, istatus )
  i_t  = ipnts(1)
  i_st = ipnts(2)
  i_vp = ipnts(3)
  i_p  = ipnts(4)
  dobal = i_t>0.and.i_p>0.and.i_st>0.and.i_vp>0

  ! Allocate persistent mbundle_ws once instead of mmap/munmap every PCG iteration
  if (mbundle_ws_init) then
     if (mbundle_ws_ndim /= grady%step(1)%ndim .or. mbundle_ws_mvars /= mvars) then
        call free_bkerror_ws()
     end if
  end if
  if (.not. mbundle_ws_init) then
     if (mvars > 0) then
        call gsi_bundlemerge(mbundle_ws,grady%step(1),grady%motley(1),' add motley to step',istatus)
     else
        call gsi_bundledup(grady%step(1),mbundle_ws,' copy of step ',istatus)
     end if
     if (istatus /= 0) then
        write(6,*) ' in bkerror: trouble creating persistent work mbundle'
        call stop2(999)
     end if
     mbundle_ws_ndim  = grady%step(1)%ndim
     mbundle_ws_mvars = mvars
     mbundle_ws_init  = .true.
  end if

  im_m = grady%step(1)%grid%im
  jm_m = grady%step(1)%grid%jm
  if (nc3d > 0) then
     call gsi_bundlegetpointer(mbundle_ws,    cvars3d, ipm3, istatus)
     call gsi_bundlegetpointer(grady%step(1), cvars3d, ips3, istatus)
     km_m = size(mbundle_ws%r3(ipm3(1))%q, 3)
  else
     km_m = 0
  end if
  if (nc2d > 0) then
     call gsi_bundlegetpointer(mbundle_ws,    cvars2d, ipm2, istatus)
     call gsi_bundlegetpointer(grady%step(1), cvars2d, ips2, istatus)
  end if
  if (mvars > 0) then
     call gsi_bundlegetpointer(mbundle_ws,      cvarsmd, ipmm, istatus)
     call gsi_bundlegetpointer(grady%motley(1), cvarsmd, ipsm, istatus)
  end if

  ! Fuse sqrt_beta_s scaling directly into gradx%step -> mbundle_ws and
  ! mbundle_ws -> grady%step copies (eliminating 3 full 34.4 MB passes).
  fuse_beta_s = .false.
  b1          = one
  scale3d     = .false.
  scale2d     = .false.
  if (l_hyb_ens) then
     if (allocated(sqrt_beta_s)) then
        if (nc3d == 0 .or. size(sqrt_beta_s) >= km_m) fuse_beta_s = .true.
     end if
  end if

  if (fuse_beta_s) then
     b1 = sqrt_beta_s(1)
     do ic3=1,nc3d
        scale3d(ic3) = .not. (trim(StrUpCase(cvars3d(ic3))) == 'OZ' .and. oz_univ_static)
     end do
     do ic2=1,nc2d
        if (trim(StrUpCase(cvars2d(ic2))) == 'SST') then
           if (sst_staticB) then
              scale2d(ic2) = .false.
           else
              scale2d(ic2) = .true.
              if (mype == 0) write(6,*) 'hybrid_ensemble_isotropic*sqrt_beta_s_mult_cvec', &
                                        ': scale static SST B-error by ', b1
           end if
        else
           scale2d(ic2) = .true.
        end if
     end do

     ! Only copy aens when full bkerror() was requested (e.g. adtest_bkgerr);
     ! bkerror_static() skips the dead 137.4 MB aens copy.
     if (copy_aens .and. n_ens > 0) then
        do ii=1,nsubwin
!$omp parallel do collapse(2) schedule(static) private(nn,i)
           do nn=1,n_ens
              do i=1,grady%aens(ii,nn)%ndim
                 grady%aens(ii,nn)%values(i) = gradx%aens(ii,nn)%values(i)
              end do
           end do
        end do
     end if
     if (nsclen > 0) grady%predr(1:nsclen) = gradx%predr(1:nsclen)
     if (npclen > 0) grady%predp(1:npclen) = gradx%predp(1:npclen)
     if (ntclen > 0) grady%predt(1:ntclen) = gradx%predt(1:ntclen)
  else
     ! Non-hybrid or fallback path
     if (copy_aens .or. .not. l_hyb_ens) then
        grady = gradx
     else
        do ii=1,nsubwin
!$omp parallel do schedule(static) private(i)
           do i=1,grady%step(ii)%ndim
              grady%step(ii)%values(i) = gradx%step(ii)%values(i)
           end do
        end do
        if (nsclen > 0) grady%predr(1:nsclen) = gradx%predr(1:nsclen)
        if (npclen > 0) grady%predp(1:npclen) = gradx%predp(1:npclen)
        if (ntclen > 0) grady%predt(1:ntclen) = gradx%predt(1:ntclen)
     end if
     if (l_hyb_ens) call sqrt_beta_s_mult(grady)
  end if

  do ii=1,nsubwin
     ! Parallel copy (with fused sqrt_beta_s scaling when active) into mbundle_ws
     if (fuse_beta_s) then
!$omp parallel default(shared) private(ic3,ic2,k,j,i,sb,q3_src,q3_dst,q2_src,q2_dst)
        if (nc3d > 0) then
!$omp do collapse(2) schedule(static)
           do ic3=1,nc3d
              do k=1,km_m
                 q3_src => gradx%step(ii)%r3(ips3(ic3))%q
                 q3_dst => mbundle_ws%r3(ipm3(ic3))%q
                 if (scale3d(ic3)) then
                    sb = sqrt_beta_s(k)
                    do j=1,jm_m
                       !DIR$ IVDEP
                       do i=1,im_m
                          q3_dst(i,j,k) = sb * q3_src(i,j,k)
                       end do
                    end do
                 else
                    do j=1,jm_m
                       !DIR$ IVDEP
                       do i=1,im_m
                          q3_dst(i,j,k) = q3_src(i,j,k)
                       end do
                    end do
                 end if
              end do
           end do
!$omp end do nowait
        end if
        if (nc2d > 0) then
!$omp do schedule(static)
           do ic2=1,nc2d
              q2_src => gradx%step(ii)%r2(ips2(ic2))%q
              q2_dst => mbundle_ws%r2(ipm2(ic2))%q
              if (scale2d(ic2)) then
                 do j=1,jm_m
                    !DIR$ IVDEP
                    do i=1,im_m
                       q2_dst(i,j) = b1 * q2_src(i,j)
                    end do
                 end do
              else
                 do j=1,jm_m
                    !DIR$ IVDEP
                    do i=1,im_m
                       q2_dst(i,j) = q2_src(i,j)
                    end do
                 end do
              end if
           end do
!$omp end do nowait
        end if
        if (mvars > 0) then
!$omp do schedule(static)
           do ic2=1,mvars
              q2_src => grady%motley(ii)%r2(ipsm(ic2))%q
              q2_dst => mbundle_ws%r2(ipmm(ic2))%q
              do j=1,jm_m
                 !DIR$ IVDEP
                 do i=1,im_m
                    q2_dst(i,j) = q2_src(i,j)
                 end do
              end do
           end do
!$omp end do nowait
        end if
!$omp end parallel
     else
!$omp parallel default(shared) private(ic3,ic2,k)
        if (nc3d > 0) then
!$omp do collapse(2) schedule(static)
           do ic3=1,nc3d
              do k=1,km_m
                 mbundle_ws%r3(ipm3(ic3))%q(:,:,k) = grady%step(ii)%r3(ips3(ic3))%q(:,:,k)
              end do
           end do
!$omp end do nowait
        end if
        if (nc2d > 0) then
!$omp do schedule(static)
           do ic2=1,nc2d
              mbundle_ws%r2(ipm2(ic2))%q(:,:) = grady%step(ii)%r2(ips2(ic2))%q(:,:)
           end do
!$omp end do nowait
        end if
        if (mvars > 0) then
!$omp do schedule(static)
           do ic2=1,mvars
              mbundle_ws%r2(ipmm(ic2))%q(:,:) = grady%motley(ii)%r2(ipsm(ic2))%q(:,:)
           end do
!$omp end do nowait
        end if
!$omp end parallel
     end if

     if(dobal) then
        call gsi_bundlegetpointer ( mbundle_ws,'t' ,p_t ,istatus )
        call gsi_bundlegetpointer ( mbundle_ws,'sf',p_st,istatus )
        call gsi_bundlegetpointer ( mbundle_ws,'vp',p_vp,istatus )
        call gsi_bundlegetpointer ( mbundle_ws,'ps',p_ps,istatus )
        call tbalance(p_t,p_ps,p_st,p_vp,fpsproj,fut2ps)
     endif

     call bkgcov(mbundle_ws)

     if(dobal) call balance(p_t,p_ps,p_st,p_vp,fpsproj,fut2ps)

     ! Parallel transfer (with fused post-multiply by sqrt_beta_s) back to grady%step(ii)
     if (fuse_beta_s) then
!$omp parallel default(shared) private(ic3,ic2,k,j,i,sb,q3_src,q3_dst,q2_src,q2_dst)
        if (nc3d > 0) then
!$omp do collapse(2) schedule(static)
           do ic3=1,nc3d
              do k=1,km_m
                 q3_src => mbundle_ws%r3(ipm3(ic3))%q
                 q3_dst => grady%step(ii)%r3(ips3(ic3))%q
                 if (scale3d(ic3)) then
                    sb = sqrt_beta_s(k)
                    do j=1,jm_m
                       !DIR$ IVDEP
                       do i=1,im_m
                          q3_dst(i,j,k) = sb * q3_src(i,j,k)
                       end do
                    end do
                 else
                    do j=1,jm_m
                       !DIR$ IVDEP
                       do i=1,im_m
                          q3_dst(i,j,k) = q3_src(i,j,k)
                       end do
                    end do
                 end if
              end do
           end do
!$omp end do nowait
        end if
        if (nc2d > 0) then
!$omp do schedule(static)
           do ic2=1,nc2d
              q2_src => mbundle_ws%r2(ipm2(ic2))%q
              q2_dst => grady%step(ii)%r2(ips2(ic2))%q
              if (scale2d(ic2)) then
                 do j=1,jm_m
                    !DIR$ IVDEP
                    do i=1,im_m
                       q2_dst(i,j) = b1 * q2_src(i,j)
                    end do
                 end do
              else
                 do j=1,jm_m
                    !DIR$ IVDEP
                    do i=1,im_m
                       q2_dst(i,j) = q2_src(i,j)
                    end do
                 end do
              end if
           end do
!$omp end do nowait
        end if
!$omp end parallel
     else
!$omp parallel default(shared) private(ic3,ic2,k)
        if (nc3d > 0) then
!$omp do collapse(2) schedule(static)
           do ic3=1,nc3d
              do k=1,km_m
                 grady%step(ii)%r3(ips3(ic3))%q(:,:,k) = mbundle_ws%r3(ipm3(ic3))%q(:,:,k)
              end do
           end do
!$omp end do nowait
        end if
        if (nc2d > 0) then
!$omp do schedule(static)
           do ic2=1,nc2d
              grady%step(ii)%r2(ips2(ic2))%q(:,:) = mbundle_ws%r2(ipm2(ic2))%q(:,:)
           end do
!$omp end do nowait
        end if
!$omp end parallel
     end if
  end do

#ifdef USE_ALL_ORIGINAL
  do i=1,nsclen
     grady%predr(i)=grady%predr(i)*varprd(i)
  end do
  do i=1,npclen
     grady%predp(i)=grady%predp(i)*varprd(nsclen+i)
  end do
  if (ntclen>0) then
     do i=1,ntclen
        grady%predt(i)=grady%predt(i)*varprd(nsclen+npclen+i)
     end do
  end if
#endif /* USE_ALL_ORIGINAL */

  if (l_hyb_ens .and. .not. fuse_beta_s) then
     call sqrt_beta_s_mult(grady)
     if (.not. sst_staticB .and. mype == 0) then
        ! diagnostic already printed inside sqrt_beta_s_mult
     end if
  else if (fuse_beta_s .and. .not. sst_staticB .and. mype == 0) then
     do ic2=1,nc2d
        if (trim(StrUpCase(cvars2d(ic2))) == 'SST') then
           write(6,*) 'hybrid_ensemble_isotropic*sqrt_beta_s_mult_cvec', &
                      ': scale static SST B-error by ', b1
        end if
     end do
  end if

#ifdef USE_ALL_ORIGINAL
  call timer_fnl('bkerror')
#endif /* USE_ALL_ORIGINAL */

  return
end subroutine bkerror_impl
