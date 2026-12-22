module mod_vtrans
!$$$   module documentation block
!                .      .    .                                       .
! module:    mod_vtrans      contains all routines for vertical modes
!
!   prgmmr: parrish          org: np23                date: 2006-06-26
!
! abstract:  contains routines and variables for vertical mode 
!            generation and use in vertical transforms
!
! program history log:
!   2006-06-26
!   2007-05-08   kleist - finish vertical coordinate generalization
!   2011-07-04  todling  - fixes to run either single or double precision
!   2012-11-19  parrish - compute vertical mode information on pe 0 only, and
!                          then broadcast results to other processors.
!                          This fixes a problem with reproducibility encountered on tide.
!   2012-12-18  parrish - problem with reproducibility reappeared.  Even with all vertical mode
!                           computations done on pe 0, the library routine dgeev supplied on the WCOSS
!                           machine uses threading internally in ways that prevent reproducibility,
!                           even when computation is nominally restricted to one processor.  To fix this,
!                           available local subroutines within gsi src directory have been used in place of
!                           dgeev.  Subroutine eigen, located in raflib.f90, computes eigenvalues and
!                           eigenvectors of symmetric matrices.  The matrix qmat is not symmetric, but a
!                           rescaling produces an almost symmetric matrix.  The symmetric average of the
!                           rescaled qmat has eigenvalues and eigenvectors that differ from those of qmat
!                           by only a few percent.  Using these as starting values, inverse iteration can
!                           retrieve the desired eigenvalues and eigenvectors of qmat.  To reproduce the
!                           eigenvalues and eigenvectors of qmat obtained from dgeev to 15 digits, the
!                           inverse iteration refinement of the starting eigenvalues and eigenvectors is
!                           done in quad precision.  This requires a quad precision matrix inversion
!                           routine.  A copy of subroutine iminv in get_semimp_mats.f90 has been copied
!                           on the end of this module and given the name iminv_quad.  This is also used
!                           to get the inverse of qmat, instead of the previous method which was to
!                           construct the inverse of qmat from its eigenvalues and eigenvectors.  This
!                           required all of the eigenvalues and eigenvectors, which dgeev provided.
!                           However, by using iminv_quad, now only the first nvmodes_keep eigenvectors and
!                           eigenvalues need be computed.  The complete computation if the eigenvectors
!                           and eigenvalues without using dgeev uses less than 2 seconds for 8
!                           eigenvalue/vectors and all related computations.
!   2018-02-15  wu       - add code for fv3_regional option
!   2026-12-22  opt      - performance optimization supporting two build modes:
!                          (1) Default: 0-ULP bitwise-exact reproduction of r_quad modes using a single
!                              parallel s2g2 transpose, distributed per-mode MPI execution across ranks
!                              0..nvmodes_keep, stride-1 OpenMP-parallelized iminv_quad, and one packed
!                              MPI_Bcast.
!                          (2) -DVTRANS_USE_LAPACK (and optional -DVTRANS_HAVE_MKL): fast double-precision
!                              MPI_Allreduce mean calculation + single-threaded LAPACK dgeev/dgetrf/dgetrs.
!
! subroutines included:
!   sub init_vtrans              - initialize vertical mode related variables
!   sub create_vtrans            - allocate and load vert mode variables
!   sub destroy_vtrans           - deallocate vert mode variables
!   sub getabc                   -
!   sub vtrans_inv               - physical space u,v,T,p --> vert transformed u,v,phi
!   sub vtrans_inv_ad            - adjoint of vtrans_inv
!   sub vtrans                   - vert transformed u,v,phi --> physical space u,v,T,p
!   sub vtrans_ad                - adjoint of vtrans
!
! Variable Definitions:
!   def nvmodes_keep             - number of vertical modes to keep ( <= nsig )
!   def speeds                   - phase speeds of vertical modes
!   def vmodes                   - vertical modes
!   def dualmodes                - dual vertical modes
!   def phihat2t                 - matrix operator to convert phihat to T
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!
!$$$ end documentation block

  use m_kinds,only: r_kind,i_kind
  implicit none

! set default to private
  private
! set subroutines to public
  public :: init_vtrans
  public :: create_vtrans
  public :: destroy_vtrans
  public :: getabc
  public :: vtrans_inv
  public :: vtrans_inv_ad
  public :: vtrans
  public :: vtrans_ad
! set passed variables to public
  public :: nvmodes_keep,depths,speeds

  integer(i_kind) nvmodes_keep
  real(r_kind),dimension(:),allocatable:: depths,speeds
  real(r_kind),dimension(:,:),allocatable:: vmodes,phihat2t,dualmodes
  real(r_kind),dimension(:,:),allocatable:: t2phihat
  real(r_kind),dimension(:),allocatable:: p2phihat,phihat2p

  character(len=*),parameter::myname='mod_vtrans'

contains

  subroutine init_vtrans
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    init_vtrans     set default values for vtrans variables
!   prgmmr: parrish         org: np23                date: 2006-06-26
!
! abstract: set default values for vtrans variables
!
! program history log:
!   2006-06-26  parrish
!
!   input argument list:
!
!   output argument list:
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!
!$$$ end documentation block
    implicit none

    nvmodes_keep=0

  end subroutine init_vtrans

  subroutine create_vtrans(mype,ntguessig)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    create_vtrans   get vertical functions for dynamic constraint
!   prgmmr: parrish        org: np23         date:  2006-06-26
!
! abstract:  using linearization of dynamics about rest state, derive
!             coupling matrix and obtain eigenvectors/values
!             (linearization follows Juang, 2005, NCEP Office Note 445)
!            The conversion from mass variable to T,p follows the 
!            Machenhauer-Phillips approach, pointed out by R. Errico
!            in a conversation on 7-11-2006.
!
!           Briefly, the linear equations used to define the vertical
!            modes are
!
!             dD/dt = -laplacian ( H*p + A*T )                          (1)
!
!             dT/dt = -B*D                                              (2)
!
!             dp/dt = -S*D                                              (3)
!
!                 where D is divergence, p is surface pressure, T is virtual temperature,
!
!                    and the matrices H, A, B, S are as defined in ON 445.
!
!           Taking the time derivative of (1) and substituting from (2) and (3)
!           yields an equation for just divergence,
!
!              d2D/dt2 = -Q * laplacian(D)
!
!                 Q = H*S + A*B
!
!           The vertical modes are the right eigenvectors of Q and the
!           scale geopotential values for each vertical mode are the eigenvalues of Q.
!
!                 Q = U*E*V(transpose)
!
!           To transform from physical space to vertical modes, first form
!           the mass variable
!
!                 M = H*p + A*T
!
!           Then the transform variables are
!
!            (Mhat,uhat,vhat) = V(transpose)*(M,u,v)
!
!           To return from mode space to physical space, we have
!
!             (M,u,v) = U*(Mhat,uhat,vhat)
!
!           Finally, to get T,p from M using the Machenhauer-Phillips approach,
!
!              T = B*Q**(-1)*M
!
!              p = S*Q**(-1)*M
!
!           The above is only strictly valid for T and p small perturbations in gravity modes
!           only, but that is the application for which this code is intended.
!
!
! program history log:
!   2006-06-26  parrish
!   2007-02-26  yang    - replace IBM subroutine of dgeev by GSI dgeev
!   2010-04-01  treadon - move strip to gridmod
!   2012-11-19  parrish - compute vertical mode information on pe 0 only, and
!                          then broadcast results to other processors.
!                          This fixes a problem with reproducibility encountered on tide.
!   2012-12-18  parrish - substantial rewrite of this code to allow use of all local code.
!                          r_quad precision has been used in eigenvalue/eigenvector computation 
!                          to get agreement with eigenvalues/eigenvectors from library routine dgeev,
!                          which has been replaced in this version.  It appears that reproducibility
!                          has been restored.  (See more extensive comment at top of this module.)
!   2013-10-19  todling - metguess now holds background 
!   2026-12-22  opt     - replace nsig+1 sequential general_sub2grid calls with single parallel
!                          s2g2 transpose (default bitwise-exact) or single MPI_Allreduce
!                          (-DVTRANS_USE_LAPACK); distribute mode refinement across ranks
!                          0..nvmodes_keep or use single-threaded LAPACK dgeev/dgetrf/dgetrs;
!                          pack final broadcast into one MPI_Bcast.
!
!
! usage:
!   input argument list:
!       mype     - current processor number
!
!   output argument list:
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!
!$$$ end documentation block
    use m_kinds, only: r_quad,r_double
    use constants,only: zero,one,one_tenth,ten
    use gridmod,only: lat2,lon2,nsig,nlat,nlon
    use m_mpimod,only: mpi_rtype,gsi_mpi_comm_world,ierror,mpi_integer
    use general_sub2grid_mod, only: general_sub2grid
    use general_commvars_mod, only: g1,s2g2
    use gsi_metguess_mod, only: gsi_metguess_bundle
    use gsi_bundlemod, only: gsi_bundlegetpointer
    use mpeu_util, only: die
    use gsi_io, only: verbose
    use mpi, only: MPI_SUM, MPI_STATUS_IGNORE
    implicit none

!   Declare passed variables
    integer(i_kind),intent(in   ) :: mype
    integer(i_kind),intent(in   ) :: ntguessig

!   Declare local variables
    character(len=*),parameter::myname_=myname//'*create_vtrans'
    integer(i_kind) i,j,k,n
    real(r_kind) count,psbar
    real(r_kind) sum
    real(r_kind),dimension(nsig+1):: local_sums,global_sums
    real(r_kind),dimension(nsig+1)::pbar
    real(r_kind),dimension(nsig)::tbar
    real(r_kind),dimension(nsig+1)::ahat,bhat,chat
    real(r_kind),dimension(nsig)::hmat,smat,sqmatinv
    real(r_kind),dimension(nsig,nsig)::amat,bmat,qmat,bqmatinv
    real(r_kind),allocatable,dimension(:):: swww,swwwd,bcast_buf,mode_pkt
    real(r_kind),allocatable,dimension(:,:):: szzz,szzzd
    real(r_kind),dimension(:,:  ),pointer:: ges_ps_nt=>NULL()
    real(r_kind),dimension(:,:,:),pointer:: ges_tv_nt=>NULL()
    integer(i_kind) ier,istatus,npe_world,npack,idx,mode_pe,tag_mode
#ifndef VTRANS_USE_LAPACK
    real(r_kind),allocatable,dimension(:,:,:,:):: worksub_all,hwork_all
    real(r_kind),dimension(nsig,nsig)::qmatinv
    integer(i_kind) lpivot(nsig),mpivot(nsig)
    real(r_quad) qmatinv_quad(nsig,nsig),detqmat_quad
#endif
    logical print_verbose

!   set workpe / print_verbose (work consolidated onto rank 0 & helpers 1..nvmodes_keep):

    npe_world=g1%npe
    print_verbose=.false.
    if(verbose .and. mype==0) print_verbose=.true.

!    obtain vertical coordinate constants ahat,bhat,chat
    call getabc(ahat,bhat,chat)

!   get global mean T and ps

!   count:
!  Not clear if area weighting would be better.
    count=one/float(nlat*nlon)

    ier=0
    call gsi_bundlegetpointer (gsi_metguess_bundle(ntguessig),'ps',ges_ps_nt, istatus)
    ier=ier+istatus
    call gsi_bundlegetpointer (gsi_metguess_bundle(ntguessig),'tv',ges_tv_nt, istatus)
    ier=ier+istatus
    if(ier/=0) call die(myname_,'missing require variables, ier=', ier)

!   psbar and tbar:

#ifdef VTRANS_USE_LAPACK
!   Fast double-precision path: sum interior subdomain (2:lat2-1, 2:lon2-1) locally
!   and reduce all nsig+1 scalars in a single MPI_Allreduce.
    local_sums=zero
    sum=zero
    do j=2,lon2-1
       do i=2,lat2-1
          sum=sum+ges_ps_nt(i,j)
       end do
    end do
    local_sums(1)=sum

    !$omp parallel do schedule(static) private(k,i,j,sum)
    do k=1,nsig
       sum=zero
       do j=2,lon2-1
          do i=2,lat2-1
             sum=sum+ges_tv_nt(i,j,k)
          end do
       end do
       local_sums(k+1)=sum
    end do

    call mpi_allreduce(local_sums,global_sums,nsig+1,mpi_rtype,MPI_SUM, &
                       gsi_mpi_comm_world,ierror)
#else
!   Bitwise-exact (0-ULP) path: transpose ps and all nsig levels of tv in a single
!   parallel general_sub2grid(s2g2, ...) call, preserving the exact (i=1..nlat, j=1..nlon)
!   summation order of the original per-level hwork loops.
    allocate(worksub_all(1,lat2,lon2,nsig+1))
    allocate(hwork_all(s2g2%inner_vars,s2g2%nlat,s2g2%nlon,s2g2%kbegin_loc:s2g2%kend_alloc))

    !$omp parallel do schedule(static) private(k,j,i)
    do k=1,nsig+1
       if(k==1) then
          do j=1,lon2
             do i=1,lat2
                worksub_all(1,i,j,1)=ges_ps_nt(i,j)
             end do
          end do
       else
          do j=1,lon2
             do i=1,lat2
                worksub_all(1,i,j,k)=ges_tv_nt(i,j,k-1)
             end do
          end do
       end if
    end do

    call general_sub2grid(s2g2,worksub_all,hwork_all)
    deallocate(worksub_all)

    local_sums=zero
    if(s2g2%kend_loc>=s2g2%kbegin_loc) then
       !$omp parallel do schedule(static) private(k,j,i,sum)
       do k=s2g2%kbegin_loc,s2g2%kend_loc
          sum=zero
          do j=1,nlon
             do i=1,nlat
                sum=sum+hwork_all(1,i,j,k)
             end do
          end do
          local_sums(k)=sum
       end do
    end if
    deallocate(hwork_all)

    call mpi_allreduce(local_sums,global_sums,nsig+1,mpi_rtype,MPI_SUM, &
                       gsi_mpi_comm_world,ierror)
#endif

    psbar=ten*count*global_sums(1)
    do k=1,nsig+1
       pbar(k)=ahat(k)+bhat(k)*psbar     !  + chat(k)*(T/T0)**(1/kappa)   --- add later
    end do
    do k=1,nsig
       tbar(k)=count*global_sums(k+1)
    end do
  
    if(print_verbose) then
       do k=1,nsig
          write(6,'(" k,pbar,tbar = ",i5,2f18.9)')k,pbar(k),tbar(k)
       end do
       k=nsig+1
       write(6,'(" k,pbar      = ",i5,f18.9)')k,pbar(k)
    end if

!    allocate variables used in vertical mode transformations:

    if(.not.allocated(depths)) allocate(depths(nvmodes_keep))
    if(.not.allocated(speeds)) allocate(speeds(nvmodes_keep))
    if(.not.allocated(vmodes)) allocate(vmodes(nsig,nvmodes_keep))
    if(.not.allocated(dualmodes)) allocate(dualmodes(nsig,nvmodes_keep))
    if(.not.allocated(phihat2t)) allocate(phihat2t(nsig,nvmodes_keep))
    if(.not.allocated(phihat2p)) allocate(phihat2p(nvmodes_keep))
    if(.not.allocated(p2phihat)) allocate(p2phihat(nvmodes_keep))
    if(.not.allocated(t2phihat)) allocate(t2phihat(nsig,nvmodes_keep))

#ifdef VTRANS_USE_LAPACK
if(mype==0) then    ! BEGIN MYPE=0 LAPACK SECTION !!!!!!!!!!!!!

    hmat=zero ; smat=zero ; amat=zero ; bmat=zero

! Get matrices for variable transforms/vertical modes
    call get_semimp_mats(tbar,pbar,bhat,chat,amat,bmat,hmat,smat)

!   qmat = hmat*smat + amat*bmat

    do j=1,nsig
       do i=1,nsig
          qmat(i,j)=hmat(i)*smat(j)
          do k=1,nsig
             qmat(i,j)=qmat(i,j)+amat(i,k)*bmat(k,j)
          end do
       end do
    end do

!   get eigenvalues, eigenvectors, and B*Q**(-1), S*Q**(-1) via single-threaded LAPACK

    if(.not.allocated(swww)) allocate(swww(nvmodes_keep))
    if(.not.allocated(swwwd)) allocate(swwwd(nvmodes_keep))
    if(.not.allocated(szzz)) allocate(szzz(nsig,nvmodes_keep))
    if(.not.allocated(szzzd)) allocate(szzzd(nsig,nvmodes_keep))

    call lapack_eigvv_and_qinv(qmat,bmat,hmat,smat,nsig,nvmodes_keep, &
                               swww,szzz,swwwd,szzzd,bqmatinv,sqmatinv)

end if              ! END MYPE=0 LAPACK SECTION !!!!!!!!!!!!!
#else
if(mype<=min(nvmodes_keep,npe_world-1)) then    ! BEGIN DISTRIBUTED WORKER SECTION !!!!!!!!!!!!!

    hmat=zero ; smat=zero ; amat=zero ; bmat=zero

! Get matrices for variable transforms/vertical modes
    call get_semimp_mats(tbar,pbar,bhat,chat,amat,bmat,hmat,smat)

!   qmat = hmat*smat + amat*bmat

    do j=1,nsig
       do i=1,nsig
          qmat(i,j)=hmat(i)*smat(j)
          do k=1,nsig
             qmat(i,j)=qmat(i,j)+amat(i,k)*bmat(k,j)
          end do
       end do
    end do

!  get inverse of Q using iminv_quad (on rank 0 while ranks 1..nvmodes_keep refine modes)

    if(mype==0) then
       qmatinv_quad=qmat
       call iminv_quad(qmatinv_quad,nsig,detqmat_quad,lpivot,mpivot)
       qmatinv=qmatinv_quad
    end if

!   check inverse

 !errormax=zero
 !do j=1,nsig
 !   do i=1,nsig
 !      sum=zero
 !      if(i==j) sum=-one
 !      do k=1,nsig
 !         sum=sum+qmat(i,k)*qmatinv(k,j)
 !      end do
 !      errormax=max(abs(sum),errormax)
 !   end do
 !end do
 !write(6,*)' error in qmatinv =',errormax

!     next get eigenvalues and eigenvectors (distributed across ranks mod(k, npe_world)).

    if(.not.allocated(swww)) allocate(swww(nvmodes_keep))
    if(.not.allocated(swwwd)) allocate(swwwd(nvmodes_keep))
    if(.not.allocated(szzz)) allocate(szzz(nsig,nvmodes_keep))
    if(.not.allocated(szzzd)) allocate(szzzd(nsig,nvmodes_keep))
    swww=zero ; swwwd=zero ; szzz=zero ; szzzd=zero

    do k=1,nvmodes_keep
       mode_pe=mod(k,npe_world)
       if(mype==mode_pe) then
          call special_eigvv_range(qmat,hmat,smat,nsig,swww,szzz,swwwd,szzzd,nvmodes_keep,k,k)
       end if
    end do

    allocate(mode_pkt(2*nsig+2))
    do k=1,nvmodes_keep
       mode_pe=mod(k,npe_world)
       if(mode_pe/=0) then
          tag_mode=1900+k
          if(mype==mode_pe) then
             mode_pkt(1)=swww(k)
             mode_pkt(2)=swwwd(k)
             mode_pkt(3:nsig+2)=szzz(1:nsig,k)
             mode_pkt(nsig+3:2*nsig+2)=szzzd(1:nsig,k)
             call mpi_send(mode_pkt,2*nsig+2,mpi_rtype,0,tag_mode,gsi_mpi_comm_world,ierror)
          else if(mype==0) then
             call mpi_recv(mode_pkt,2*nsig+2,mpi_rtype,mode_pe,tag_mode, &
                           gsi_mpi_comm_world,MPI_STATUS_IGNORE,ierror)
             swww(k)=mode_pkt(1)
             swwwd(k)=mode_pkt(2)
             szzz(1:nsig,k)=mode_pkt(3:nsig+2)
             szzzd(1:nsig,k)=mode_pkt(nsig+3:2*nsig+2)
          end if
       end if
    end do
    deallocate(mode_pkt)

    if(mype==0) then
       do j=1,nsig
          do i=1,nsig
             bqmatinv(i,j)=zero
             do k=1,nsig
                bqmatinv(i,j)=bqmatinv(i,j)+bmat(i,k)*qmatinv(k,j)
             end do
          end do
       end do
       do j=1,nsig
          sqmatinv(j)=zero
          do i=1,nsig
             sqmatinv(j)=sqmatinv(j)+smat(i)*qmatinv(i,j)
          end do
       end do
    else
       deallocate(swww,swwwd,szzz,szzzd)
    end if

end if  ! END DISTRIBUTED WORKER SECTION !!!!!!!!!!!!!
#endif

if(mype==0) then    ! BEGIN MYPE=0 FINAL TRANSFORM ASSEMBLY !!!!!!!!!!!!!

   do k=1,nvmodes_keep
      depths(k)=swww(k)
      speeds(k)=sqrt(depths(k))
      do j=1,nsig
         vmodes(j,k)=szzz(j,k)
         dualmodes(j,k)=szzzd(j,k)
      end do
   end do

!   next compute p2phihat and t2phihat

  t2phihat=zero
  p2phihat=zero
  do n=1,nvmodes_keep
     do k=1,nsig
        do j=1,nsig
           t2phihat(k,n)=t2phihat(k,n)+szzzd(j,n)*amat(j,k)
        end do
        p2phihat(n)=p2phihat(n)+szzzd(k,n)*hmat(k)
     end do
  end do
  p2phihat=ten*p2phihat ! in this code, p is in units of mb, but in gsi, p is in cb -- change later

!   finally compute phihat2p, phihat2t

  do j=1,nvmodes_keep
     sum=zero
     do k=1,nsig
        sum=sum+sqmatinv(k)*szzz(k,j)
     end do
     phihat2p(j)=sum
     do i=1,nsig
        sum=zero
        do k=1,nsig
           sum=sum+bqmatinv(i,k)*szzz(k,j)
        end do
        phihat2t(i,j)=sum
     end do
  end do
  phihat2p=one_tenth*phihat2p ! local units are mb, but gsi units are cb--fix later

  deallocate(swww,swwwd,szzz,szzzd)
end if  ! END MYPE=0 FINAL TRANSFORM ASSEMBLY !!!!!!!!!!!!!

!  BROADCAST RESULTS FROM ABOVE SECTION TO ALL PES (single packed MPI_Bcast)

    npack=4*nvmodes_keep+4*nsig*nvmodes_keep
    allocate(bcast_buf(npack))

    if(mype==0) then
       idx=0
       bcast_buf(idx+1:idx+nvmodes_keep)=depths(:)   ; idx=idx+nvmodes_keep
       bcast_buf(idx+1:idx+nvmodes_keep)=speeds(:)   ; idx=idx+nvmodes_keep
       bcast_buf(idx+1:idx+nvmodes_keep)=p2phihat(:) ; idx=idx+nvmodes_keep
       bcast_buf(idx+1:idx+nvmodes_keep)=phihat2p(:) ; idx=idx+nvmodes_keep
       bcast_buf(idx+1:idx+nsig*nvmodes_keep)=reshape(vmodes,   [nsig*nvmodes_keep]) ; idx=idx+nsig*nvmodes_keep
       bcast_buf(idx+1:idx+nsig*nvmodes_keep)=reshape(phihat2t, [nsig*nvmodes_keep]) ; idx=idx+nsig*nvmodes_keep
       bcast_buf(idx+1:idx+nsig*nvmodes_keep)=reshape(dualmodes,[nsig*nvmodes_keep]) ; idx=idx+nsig*nvmodes_keep
       bcast_buf(idx+1:idx+nsig*nvmodes_keep)=reshape(t2phihat, [nsig*nvmodes_keep])
    end if

    call mpi_bcast(bcast_buf,npack,mpi_rtype,0,gsi_mpi_comm_world,ierror)

    if(mype/=0) then
       idx=0
       depths(:)  =bcast_buf(idx+1:idx+nvmodes_keep) ; idx=idx+nvmodes_keep
       speeds(:)  =bcast_buf(idx+1:idx+nvmodes_keep) ; idx=idx+nvmodes_keep
       p2phihat(:)=bcast_buf(idx+1:idx+nvmodes_keep) ; idx=idx+nvmodes_keep
       phihat2p(:)=bcast_buf(idx+1:idx+nvmodes_keep) ; idx=idx+nvmodes_keep
       vmodes(:,:)   =reshape(bcast_buf(idx+1:idx+nsig*nvmodes_keep),[nsig,nvmodes_keep]) ; idx=idx+nsig*nvmodes_keep
       phihat2t(:,:) =reshape(bcast_buf(idx+1:idx+nsig*nvmodes_keep),[nsig,nvmodes_keep]) ; idx=idx+nsig*nvmodes_keep
       dualmodes(:,:)=reshape(bcast_buf(idx+1:idx+nsig*nvmodes_keep),[nsig,nvmodes_keep]) ; idx=idx+nsig*nvmodes_keep
       t2phihat(:,:) =reshape(bcast_buf(idx+1:idx+nsig*nvmodes_keep),[nsig,nvmodes_keep])
    end if

    deallocate(bcast_buf)

  end subroutine create_vtrans

  subroutine destroy_vtrans
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    destroy_vtrans   remove space used by vtrans routines
!   prgmmr: parrish        org: np23         date:  2006-06-26
!
! abstract:  remove space used in vertical mode transformations
!
! program history log:
!   2006-06-26  parrish
!
!
! usage:
!   input argument list:
!
!   output argument list:
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!
!$$$ end documentation block
    implicit none

!    deallocate variables used in vertical mode transformations:

    deallocate(depths,speeds,vmodes,dualmodes)
    deallocate(phihat2t,phihat2p,p2phihat,t2phihat)

  end subroutine destroy_vtrans

  subroutine getabc(ahat,bhat,chat)
!$$$  subprogram documentation block
!
! subprogram:    getabc       get pressure constants
!
!   prgmmr: parrish          org: np22                date: 2006-05-04
!
! abstract: return constants used to get 3d pressure field at interfaces based on
!            generalized vertical coordinate
!
! program history log:
!   2006-05-04  kleist
!   2010-12-17  pagowski - add cmaq
!
! usage:
!   input argument list:
!
!   output argument list:
!     ahat       -   p(i,j,k)  = ahat(k) + bhat(k)*psfc(i,j)+chat(k)*(T(i,j,k)/T0(k))**(1/kappa)
!     bhat       -
!     chat       -
!
!$$$ end documentation block
    use constants,only: zero,ten
    use gridmod,only: nsig,ak5,bk5,ck5
#ifdef USE_ALL_ORIGINAL
    use gridmod,only: wrf_nmm_regional,nems_nmmb_regional,eta1_ll,eta2_ll,pdtop_ll,pt_ll,cmaq_regional
    use gridmod,only: fv3_regional
#endif /* USE_ALL_ORIGINAL */
    implicit none

!   Declare passed variables
    real(r_kind),dimension(nsig+1),intent(  out) :: ahat,bhat,chat

!   Declare local variables
    integer(i_kind) k

#ifdef USE_ALL_ORIGINAL
    if(wrf_nmm_regional.or.nems_nmmb_regional.or.cmaq_regional) then
       do k=1,nsig+1
          ahat(k)=eta1_ll(k)*pdtop_ll-eta2_ll(k)*(pdtop_ll+pt_ll)+pt_ll
          bhat(k)=eta2_ll(k)
          chat(k)=zero
       end do
    elseif(fv3_regional) then
       do k=1,nsig+1
          ahat(k)=eta1_ll(k)*0.01_r_kind
          bhat(k)=eta2_ll(k)
          chat(k)=zero
       end do
    else
#endif /* USE_ALL_ORIGINAL */
       do k=1,nsig+1
          ahat(k)=ak5(k)*ten
          bhat(k)=bk5(k)
          chat(k)=ck5(k)*ten
       end do
#ifdef USE_ALL_ORIGINAL
    end if
#endif /* USE_ALL_ORIGINAL */

    return
  end subroutine getabc

  subroutine vtrans_inv(uhat,vhat,phihat,u,v,t,p)
!$$$  subprogram documentation block
!                .      .    .
! subprogram:    vtrans_inv
!
!   prgrmmr:
!
! abstract:
!
! program history log:
!   2008-05-29  safford -- add subprogram doc block
!
!   input argument list:
!     uhat,vhat,phihat
!
!   output argument list:
!     u,v,t
!     p
!
! attributes:
!   language:  f90
!   machine:   ibm RS/6000 SP
!
!$$$ end documentation block

    use gridmod,only: lat2,lon2,nsig
    use constants,only: zero
    implicit none

    real(r_kind),dimension(lat2,lon2,nvmodes_keep),intent(in   ) :: uhat,vhat,phihat
    real(r_kind),dimension(lat2,lon2,nsig)        ,intent(  out) :: u,v,t
    real(r_kind),dimension(lat2,lon2)             ,intent(  out) :: p

    integer(i_kind) i,j,k,n


!$omp parallel do schedule(static) private(n,i,j,k)
    do k=1,nsig
       do n=1,nvmodes_keep
          do j=1,lon2
             do i=1,lat2
                u(i,j,k)=u(i,j,k)+vmodes(k,n)*uhat(i,j,n)
                v(i,j,k)=v(i,j,k)+vmodes(k,n)*vhat(i,j,n)
                t(i,j,k)=t(i,j,k)+phihat2t(k,n)*phihat(i,j,n)
             end do
          end do
          if( k == 1)then
             do j=1,lon2
                do i=1,lat2
                   p(i,j)=p(i,j)+phihat2p(n)*phihat(i,j,n)
                end do
             end do
          end if
       end do
    end do

  end subroutine vtrans_inv

  subroutine vtrans_inv_ad(uhat,vhat,phihat,u,v,t,p)
!$$$  subprogram documentation block
!                .      .    .
! subprogram:    vtrans_inv_ad
!
!   prgrmmr:
!
! abstract:
!
! program history log:
!   2008-05-29  safford -- add subprogram doc block
!
!   input argument list:
!     uhat,vhat,phihat
!     u,v,t
!     p
!
!   output argument list:
!     uhat,vhat,phihat
!
! attributes:
!   language:  f90
!   machine:   ibm RS/6000 SP
!
!$$$ end documentation block
    use gridmod,only: lat2,lon2,nsig
    use constants,only: zero
    implicit none

    real(r_kind),dimension(lat2,lon2,nvmodes_keep),intent(inout) :: uhat,vhat,phihat
    real(r_kind),dimension(lat2,lon2,nsig)        ,intent(in   ) :: u,v,t
    real(r_kind),dimension(lat2,lon2)             ,intent(in   ) :: p

    integer(i_kind) i,j,k,n

!$omp parallel do schedule(static) private(n,i,j,k)
    do n=1,nvmodes_keep
       do k=1,nsig
          do j=1,lon2
             do i=1,lat2
                uhat(i,j,n)=uhat(i,j,n)+vmodes(k,n)*u(i,j,k)
                vhat(i,j,n)=vhat(i,j,n)+vmodes(k,n)*v(i,j,k)
                phihat(i,j,n)=phihat(i,j,n)+phihat2t(k,n)*t(i,j,k)
             end do
          end do
       end do
       do j=1,lon2
          do i=1,lat2
             phihat(i,j,n)=phihat(i,j,n)+phihat2p(n)*p(i,j)
          end do
       end do
    end do

  end subroutine vtrans_inv_ad

  subroutine vtrans(u,v,t,p,uhat,vhat,phihat)
!$$$  subprogram documentation block
!                .      .    .
! subprogram:    vtrans
!
!   prgrmmr:
!
! abstract:
!
! program history log:
!   2008-05-29  safford -- add subprogram doc block
!
!   input argument list:
!     u,v,t
!     p
!
!   output argument list:
!     uhat,vhat,phihat
!
! attributes:
!   language:  f90
!   machine:   ibm RS/6000 SP
!
!$$$ end documentation block

    use gridmod,only: lat2,lon2,nsig
    use constants,only: zero
    implicit none

    real(r_kind),dimension(lat2,lon2,nsig)        ,intent(in   ) :: u,v,t
    real(r_kind),dimension(lat2,lon2)             ,intent(in   ) :: p
    real(r_kind),dimension(lat2,lon2,nvmodes_keep),intent(  out) :: uhat,vhat,phihat

    integer(i_kind) i,j,k,n


!$omp parallel do schedule(static) private(n,i,j,k)
    do n=1,nvmodes_keep
       do j=1,lon2
          do i=1,lat2
             uhat(i,j,n)=zero
             vhat(i,j,n)=zero
             phihat(i,j,n)=p2phihat(n)*p(i,j)
          enddo
       enddo
       do k=1,nsig
          do j=1,lon2
             do i=1,lat2
                uhat(i,j,n)=uhat(i,j,n)+dualmodes(k,n)*u(i,j,k)
                vhat(i,j,n)=vhat(i,j,n)+dualmodes(k,n)*v(i,j,k)
                phihat(i,j,n)=phihat(i,j,n)+t2phihat(k,n)*t(i,j,k)
             end do
          end do
       end do
    end do

  end subroutine vtrans

  subroutine vtrans_ad(u,v,t,p,uhat,vhat,phihat)
!$$$  subprogram documentation block
!                .      .    .
! subprogram:    vtrans_ad
!
!   prgrmmr:
!
! abstract:
!
! program history log:
!   2008-05-29  safford -- add subprogram doc block
!
!   input argument list:
!     u,v,t
!     p
!     uhat,vhat,phihat
!
!   output argument list:
!     u,v,t
!     p
!
! attributes:
!   language:  f90
!   machine:   ibm RS/6000 SP
!
!$$$ end documentation block

    use gridmod,only: lat2,lon2,nsig
    implicit none
 
    real(r_kind),dimension(lat2,lon2,nsig)        ,intent(inout) :: u,v,t
    real(r_kind),dimension(lat2,lon2)             ,intent(inout) :: p
    real(r_kind),dimension(lat2,lon2,nvmodes_keep),intent(in   ) :: uhat,vhat,phihat

    integer(i_kind) i,j,k,n

!$omp parallel do schedule(static) private(n,i,j,k)
    do k=1,nsig
       do n=1,nvmodes_keep
          do j=1,lon2
             do i=1,lat2
                u(i,j,k)=u(i,j,k)+dualmodes(k,n)*uhat(i,j,n)
                v(i,j,k)=v(i,j,k)+dualmodes(k,n)*vhat(i,j,n)
                t(i,j,k)=t(i,j,k)+t2phihat(k,n)*phihat(i,j,n)
             end do
          end do
          if(k == 1)then
             do j=1,lon2
               do i=1,lat2
                  p(i,j)=p(i,j)+p2phihat(n)*phihat(i,j,n)
               end do
             end do
          end if
       end do
    end do

  end subroutine vtrans_ad

end module mod_vtrans

#ifdef VTRANS_USE_LAPACK
subroutine lapack_eigvv_and_qinv(qmat0,bmat0,hmat0,smat0,nmat,nvmodes_keep, &
                                 swww0,szzz0,swwwd0,szzzd0,bqmatinv0,sqmatinv0)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    lapack_eigvv_and_qinv  LAPACK replacement for special_eigvv + iminv_quad
!   prgmmr: opt            org:                      date:  2026-12-22
!
! abstract:  Compute top nvmodes_keep eigenvalues and left/right eigenvectors of qmat0
!            using single-threaded LAPACK dgeev on symmetrically scaled qtildemat,
!            followed by unscaling, sign-convention enforcement, and joint biorthogonal
!            normalization, plus LU-based solve (dgetrf/dgetrs) for B*Q**(-1) and S*Q**(-1).
!
! usage:
!   input argument list:
!     qmat0,bmat0,hmat0,smat0,nmat,nvmodes_keep
!
!   output argument list:
!     swww0,szzz0,swwwd0,szzzd0,bqmatinv0,sqmatinv0
!
!$$$ end documentation block
  use m_kinds, only: r_kind, r_double, i_kind
  use mpeu_util, only: die
  implicit none

  integer(i_kind), intent(in)    :: nmat, nvmodes_keep
  real(r_kind),    intent(in)    :: qmat0(nmat,nmat), bmat0(nmat,nmat)
  real(r_kind),    intent(in)    :: hmat0(nmat), smat0(nmat)
  real(r_kind),    intent(inout) :: swww0(nvmodes_keep), swwwd0(nvmodes_keep)
  real(r_kind),    intent(inout) :: szzz0(nmat,nvmodes_keep), szzzd0(nmat,nvmodes_keep)
  real(r_kind),    intent(out)   :: bqmatinv0(nmat,nmat), sqmatinv0(nmat)

  real(r_double) :: rmat(nmat), qtildemat(nmat,nmat)
  real(r_double) :: wr(nmat), wi(nmat), vl(nmat,nmat), vr(nmat,nmat)
  real(r_double) :: qlu(nmat,nmat), rhs_bt(nmat,nmat), rhs_s(nmat,1)
  real(r_double), allocatable :: work(:)
  real(r_double) :: work_query(1), norm_fac
  integer :: ipiv(nmat), idx(nmat), lwork, info, n8
  integer(i_kind) :: i, j, k, imax, itmp
#ifdef VTRANS_HAVE_MKL
  integer :: prev_mkl_threads
  integer, external :: mkl_set_num_threads_local
#endif

  external :: dgeev, dgetrf, dgetrs

  n8 = int(nmat)

#ifdef VTRANS_HAVE_MKL
  prev_mkl_threads = mkl_set_num_threads_local(1)
#endif

  do i = 1, nmat
     rmat(i) = sqrt(real(hmat0(i), r_double) * real(smat0(i), r_double))
  end do
  do j = 1, nmat
     do i = 1, nmat
        qtildemat(i,j) = rmat(i) * rmat(j) * real(qmat0(i,j), r_double) / &
                         (real(hmat0(i), r_double) * real(smat0(j), r_double))
     end do
  end do

  lwork = -1
  call dgeev('V', 'V', n8, qtildemat, n8, wr, wi, vl, n8, vr, n8, work_query, lwork, info)
  lwork = max(8 * n8, int(work_query(1)))
  allocate(work(lwork))
  call dgeev('V', 'V', n8, qtildemat, n8, wr, wi, vl, n8, vr, n8, work, lwork, info)
  deallocate(work)
  if (info /= 0) call die('lapack_eigvv_and_qinv', 'dgeev failed, info=', int(info, i_kind))

  do i = 1, nmat
     idx(i) = int(i)
  end do
  do i = 1, nvmodes_keep
     imax = i
     do j = i + 1, nmat
        if (wr(idx(j)) > wr(idx(imax))) imax = j
     end do
     if (imax /= i) then
        itmp      = idx(i)
        idx(i)    = idx(imax)
        idx(imax) = int(itmp)
     end if
     if (abs(wi(idx(i))) > 1.0e-10_r_double * max(1.0_r_double, abs(wr(idx(i))))) then
        call die('lapack_eigvv_and_qinv', 'unexpected complex gravity mode i=', i)
     end if
  end do

  do k = 1, nvmodes_keep
     j = idx(k)
     swww0(k)  = real(wr(j), r_kind)
     swwwd0(k) = real(wr(j), r_kind)

     do i = 1, nmat
        vr(i,j) = real(hmat0(i), r_double) * vr(i,j) / rmat(i)
        vl(i,j) = real(smat0(i), r_double) * vl(i,j) / rmat(i)
     end do

     norm_fac = 1.0_r_double / sqrt(sum(vr(:,j)**2))
     if (vr(1,j) < 0.0_r_double) norm_fac = -norm_fac
     vr(:,j) = norm_fac * vr(:,j)

     norm_fac = 1.0_r_double / sqrt(sum(vl(:,j)**2))
     if (vl(1,j) < 0.0_r_double) norm_fac = -norm_fac
     vl(:,j) = norm_fac * vl(:,j)

     norm_fac = 1.0_r_double / sqrt(abs(dot_product(vr(:,j), vl(:,j))))
     do i = 1, nmat
        szzz0(i,k)  = real(norm_fac * vr(i,j), r_kind)
        szzzd0(i,k) = real(norm_fac * vl(i,j), r_kind)
     end do
  end do

  qlu = real(qmat0, r_double)
  do j = 1, nmat
     do i = 1, nmat
        rhs_bt(i,j) = real(bmat0(j,i), r_double)
     end do
     rhs_s(j,1) = real(smat0(j), r_double)
  end do

  call dgetrf(n8, n8, qlu, n8, ipiv, info)
  if (info /= 0) call die('lapack_eigvv_and_qinv', 'dgetrf failed, info=', int(info, i_kind))

  call dgetrs('T', n8, n8, qlu, n8, ipiv, rhs_bt, n8, info)
  if (info /= 0) call die('lapack_eigvv_and_qinv', 'dgetrs(B) failed, info=', int(info, i_kind))

  call dgetrs('T', n8, 1, qlu, n8, ipiv, rhs_s, n8, info)
  if (info /= 0) call die('lapack_eigvv_and_qinv', 'dgetrs(s) failed, info=', int(info, i_kind))

  do j = 1, nmat
     do i = 1, nmat
        bqmatinv0(i,j) = real(rhs_bt(j,i), r_kind)
     end do
     sqmatinv0(j) = real(rhs_s(j,1), r_kind)
  end do

#ifdef VTRANS_HAVE_MKL
  prev_mkl_threads = mkl_set_num_threads_local(prev_mkl_threads)
#endif
end subroutine lapack_eigvv_and_qinv
#endif

subroutine special_eigvv(qmat0,hmat0,smat0,nmat,swww0,szzz0,swwwd0,szzzd0,nvmodes_keep)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    special_eigvv   obtain eigenvalues and eigenvecgtors of qmat0
!   prgmmr: parrish        org: np22         date:  2012-12-18
!
! abstract:  Compute eigenvalues and eigenvectors of matrix qmat0.  Input and output
!            variables are r_kind, but internal calculations are done in r_quad to eliminate
!            possible failures in the inverse iteration algorithm used to refine
!            the accuracy of the eigenvectors and eigenvalues so as to agree
!            with those produced previously by library routine dgeev to 15
!            digits.  Because it is only necessary that the initial estimate of
!            eigenvectors and eigenvalues be near (but not too near) the desired
!            final values, the initial values are obtained using r_kind
!            precision only (subroutine eigen, located in raflib.F90).
!            Extensive testing with different initial eigenvalue/vector
!            estimates confirmed that identical r_kind precision
!            eigenvalues and eigenvectors are always obtained from the quad precision
!            inverse iteration algorithm.  This translates to exact
!            reproducibility on different numbers of processors for the full
!            analysis.
!            
!
! program history log:
!   2012-12-18  parrish
!   2026-12-22  opt     - delegate to special_eigvv_range for distributed per-mode execution
!
!
! usage:
!   input argument list:
!     qmat0,hmat0,smat0,nmat,nvmodes_keep
!
!   output argument list:
!     swww0,szzz0,swwwd0,szzzd0
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!
!$$$ end documentation block
  use m_kinds, only: r_kind,i_kind
  implicit none

  integer(i_kind),intent(in)::nmat,nvmodes_keep
  real(r_kind),intent(in)::qmat0(nmat,nmat),hmat0(nmat),smat0(nmat)
  real(r_kind),intent(inout):: swww0(nvmodes_keep),swwwd0(nvmodes_keep)
  real(r_kind),intent(inout):: szzz0(nmat,nvmodes_keep),szzzd0(nmat,nvmodes_keep)

  call special_eigvv_range(qmat0,hmat0,smat0,nmat,swww0,szzz0,swwwd0,szzzd0, &
                           nvmodes_keep,1_i_kind,nvmodes_keep)
end subroutine special_eigvv

subroutine special_eigvv_range(qmat0,hmat0,smat0,nmat,swww0,szzz0,swwwd0,szzzd0, &
                               nvmodes_keep,mode_start,mode_end)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    special_eigvv_range   obtain subset [mode_start,mode_end] of modes of qmat0
!   prgmmr: parrish        org: np22         date:  2012-12-18
!
! abstract:  Identical quad-precision inverse-iteration algorithm as special_eigvv,
!            parameterized over mode range [mode_start, mode_end] so modes 1..nvmodes_keep
!            can be refined concurrently across separate MPI ranks while preserving
!            0-ULP bitwise-identical results.
!
! program history log:
!   2012-12-18  parrish
!   2026-12-22  opt     - add mode_start, mode_end bounds and skip unused inner-loop err check
!
! usage:
!   input argument list:
!     qmat0,hmat0,smat0,nmat,nvmodes_keep,mode_start,mode_end
!
!   output argument list:
!     swww0,szzz0,swwwd0,szzzd0
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!
!$$$ end documentation block

  use m_kinds, only: r_kind,i_kind,r_quad
  use gsi_io, only: verbose

  implicit none

  integer(i_kind),intent(in)::nmat,nvmodes_keep,mode_start,mode_end
  real(r_kind),intent(in)::qmat0(nmat,nmat),hmat0(nmat),smat0(nmat)
  real(r_kind),intent(inout):: swww0(nvmodes_keep),swwwd0(nvmodes_keep)
  real(r_kind),intent(inout):: szzz0(nmat,nvmodes_keep),szzzd0(nmat,nvmodes_keep)


  real(r_quad) qmat(nmat,nmat),hmat(nmat),smat(nmat)
  real(r_quad) swww(nvmodes_keep),swwwd(nvmodes_keep)
  real(r_quad) szzz(nmat,nvmodes_keep),szzzd(nmat,nvmodes_keep)
  real(r_quad) rmat(nmat),qtildemat(nmat,nmat),atemp(nmat*nmat),btemp(nmat,nmat)
  real(r_quad) eigvals(nmat)
  integer(i_kind) i,j,k,ia,mv,iret,istop
  real(r_quad) sum
! real(r_quad) orthoerror
  real(r_quad) aminv(nmat,nmat),aminvt(nmat,nmat)
  real(r_quad) eigval_this,eigval_next
  real(r_quad) zero_quad,half_quad,one_quad
  real(r_quad) dist_to_closest_eigval,perturb_eigval
  real(r_quad) err_aminv
  real(r_kind) atemp8(nmat*nmat),btemp8(nmat,nmat)
  logical noskip,print_verbose

  if(mode_start>mode_end) return

  print_verbose = .false.
  if(verbose) print_verbose=.true.
  zero_quad=0.0_r_quad
  half_quad=0.5_r_quad
  one_quad =1.0_r_quad
  qmat=qmat0
  hmat=hmat0
  smat=smat0
  do i=1,nmat
     rmat(i)=sqrt(hmat(i)*smat(i))
  end do
  do j=1,nmat
     do i=1,nmat
        qtildemat(i,j)=rmat(i)*rmat(j)*qmat(i,j)/(hmat(i)*smat(j))
     end do
  end do

!  get eigenvalues, eigenvectors of symmetrized version 
!    of qtildemat (gives most accurate eigenvalue estimates):
  atemp=0.0_r_quad
  do i=1,nmat
     do j=i,nmat
        ia=i+(j*j-j)/2
        atemp(ia)=half_quad*(qtildemat(j,i)+qtildemat(i,j))
     end do
  end do
  mv=0
  atemp8=atemp
  call gsi_eigen(atemp8,btemp8,nmat,mv)
  btemp=btemp8
  atemp=atemp8
  do i=1,nvmodes_keep
     j=i
     ia=i+(j*j-j)/2
     eigvals(i)=atemp(ia)
  !  write(6,*)' i,ave eigvals(i)=',i,eigvals(i)
  end do

!      iterative improvement to get eigvals, eigvects of qtildemat

  do i=mode_start,mode_end
     szzz(:,i)=btemp(:,i)
     szzzd(:,i)=btemp(:,i)
!  renormalize szzz and szzzd
     sum=zero_quad
     do j=1,nmat
        sum=sum+szzz(j,i)**2
     end do
     sum=one_quad/sqrt(sum)
     if(szzz(1,i)<zero_quad) sum=-sum
     do j=1,nmat
        szzz(j,i)=sum*szzz(j,i)
     end do
     sum=zero_quad
     do j=1,nmat
        sum=sum+szzzd(j,i)**2
     end do
     sum=one_quad/sqrt(sum)
     if(szzzd(1,i)<zero_quad) sum=-sum
     do j=1,nmat
        szzzd(j,i)=sum*szzzd(j,i)
     end do
     eigval_this=eigvals(i)
     iret=0
     dist_to_closest_eigval=min( abs(eigvals(i)-eigvals(max(i-1,1           ))), &
                                 abs(eigvals(i)-eigvals(min(i+1,nvmodes_keep))) )
     if(i==1) then
        dist_to_closest_eigval=abs(eigvals(i+1)-eigvals(i))
     elseif(i==nvmodes_keep) then
        dist_to_closest_eigval=abs(eigvals(i)-eigvals(i-1))
     else
        dist_to_closest_eigval=min( abs(eigvals(i)-eigvals(max(i-1,1           ))), &
                                    abs(eigvals(i)-eigvals(min(i+1,nvmodes_keep))) )
     end if

     !write(6,*)' i,eigvals(i),dist_to_closest_eigval=',i,eigvals(i),dist_to_closest_eigval
     perturb_eigval=0.000001_r_quad*dist_to_closest_eigval
     !write(6,*)' i,perturb_eigval/eigvals(i)=',i,perturb_eigval/eigvals(i)
     !write(6,*)' precomputation of aminv with check on err_aminv'
     call iterative_improvement0(qtildemat,eigval_this,aminv,aminvt,nmat,iret,err_aminv,.true.)
     noskip=.false.
     if(err_aminv>10._r_quad**(-20).or.iret==1) then
        noskip=.true.
        eigval_this=eigval_this+perturb_eigval
     end if
     iret=0
     do j=1,10 
        if(noskip)  call iterative_improvement0(qtildemat,eigval_this,aminv,aminvt,nmat,iret,err_aminv,print_verbose)
        noskip=.true.
        if(iret==1) then
           if(print_verbose)write(6,*)' det=0 in iterative_improvement0, eigenvalue converged, it = ',j
           exit
        end if
        call iterative_improvement(eigval_this,eigval_next,aminv,aminvt,szzz(:,i),szzzd(:,i),nmat,istop)
        if(eigval_this==eigval_next) then
           if(print_verbose)write(6,*)' no change in eigenvalue, convergence to machine precision achieved, it = ',j
           exit
        end if
        eigval_this=eigval_next
        if(istop==1) then
           if(print_verbose)write(6,*)' eigval relative change less than 10**(-24), no further iteration necessary, it = ',j
           exit
        end if
     end do
     swww(i)=eigval_next
     swwwd(i)=eigval_next
     !write(6,*)' i,j,swww(i)=',i,j,swww(i)
  end do

!  compute unscaled left and right eigenvectors of "corrected" matrix qmat_c

  do k=mode_start,mode_end
     do i=1,nmat
        szzz(i,k)=hmat(i)*szzz(i,k)/rmat(i)
        szzzd(i,k)=smat(i)*szzzd(i,k)/rmat(i)
     end do
  end do

!  renormalize szzz and szzzd

  do i=mode_start,mode_end
     sum=zero_quad
     do j=1,nmat
        sum=sum+szzz(j,i)**2
     end do
     sum=one_quad/sqrt(sum)
     if(szzz(1,i)<zero_quad) sum=-sum
     do j=1,nmat
        szzz(j,i)=sum*szzz(j,i)
     end do
     sum=zero_quad
     do j=1,nmat
        sum=sum+szzzd(j,i)**2
     end do
     sum=one_quad/sqrt(sum)
     if(szzzd(1,i)<zero_quad) sum=-sum
     do j=1,nmat
        szzzd(j,i)=sum*szzzd(j,i)
     end do
  end do

!  joint normalization:

  do i=mode_start,mode_end
     sum=zero_quad
     do j=1,nmat
        sum=sum+szzz(j,i)*szzzd(j,i)
     end do
     sum=one_quad/sqrt(abs(sum))
     do j=1,nmat
        szzz(j,i)=sum*szzz(j,i)
        szzzd(j,i)=sum*szzzd(j,i)
     end do
  end do

 !orthoerror=zero_quad
 !do i=1,nvmodes_keep
 !   do j=1,nvmodes_keep
 !      sum=zero_quad
 !      if(i==j) sum=-one_quad
 !      do k=1,nmat
 !         sum=sum+szzz(k,i)*szzzd(k,j)
 !      end do
 !      orthoerror=max(abs(sum),orthoerror)
 !   end do
 !end do
 !write(6,*)' orthoerror for szzz,szzzd=',orthoerror

! check error in qmat*szzz - swww*szzz  and qmat_trans*szzzd - swww*szzzd
  
 !do i=1,nvmodes_keep
 !   sum=zero_quad
 !   rnorm=zero_quad
 !   sumd=zero_quad
 !   rnormd=zero_quad
 !   do j=1,nmat
 !      term=-swww(i)*szzz(j,i)
 !      term2=term
 !      do k=1,nmat
 !         term=term+qmat(j,k)*szzz(k,i)
 !      end do
 !      sum=sum+term**2
 !      rnorm=rnorm+term2**2
 !      term=-swww(i)*szzzd(j,i)
 !      term2=term
 !      do k=1,nmat
 !         term=term+qmat(k,j)*szzzd(k,i)
 !      end do
 !      sumd=sumd+term**2
 !      rnormd=rnormd+term2**2
 !   end do
 !   write(6,*)' i,eigval/vect error check: vec,dual errs=',i,sqrt(sum/rnorm),sqrt(sumd/rnormd)
 !end do
  do i=mode_start,mode_end
     swww0(i)   =swww(i)
     swwwd0(i)  =swwwd(i)
     szzz0(:,i) =szzz(:,i)
     szzzd0(:,i)=szzzd(:,i)
  end do
  !do i=1,nvmodes_keep
  !   write(6,*)' i,swww0(i),swwwd0(i)=',i,swww0(i),swwwd0(i)
  !   do j=1,nmat,nmat-1
  !      write(6,*)' i,j,szzz0(j,i),szzzd0(j,i)=',i,j,szzz0(j,i),szzzd0(j,i)
  !   end do
  !end do

end subroutine special_eigvv_range

subroutine iterative_improvement0(a,mu,aminv,aminvt,na,iret,errormax,check_err)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    iterative_improvement0  compute inverse of a - mu*I
!   prgmmr: parrish        org: np22         date:  2012-12-18
!
! abstract:  Compute inverse of matrix a - mu*I, where mu is current estimate of eigenvalue
!            in inverse iteration algorithm. 
!            
!
! program history log:
!   2012-12-18  parrish
!   2026-12-22  opt     - add check_err flag so O(N^3) am*aminv residual check is only
!                         evaluated when errormax is actually used (pre-check or verbose)
!
!
! usage:
!   input argument list:
!     a,mu,na,check_err
!
!   output argument list:
!     aminv,aminvt,iret,errormax
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!
!$$$ end documentation block

  use m_kinds, only: r_quad,i_kind
  use gsi_io, only: verbose
  implicit none

  integer(i_kind),intent(in)::na
  real(r_quad),intent(in)::a(na,na),mu
  real(r_quad),intent(inout)::aminv(na,na)
  real(r_quad),intent(inout)::aminvt(na,na)
  real(r_quad),intent(out):: errormax
  integer(i_kind),intent(out)::iret
  logical,intent(in)::check_err

  real(r_quad) am(na,na)
  real(r_quad) sum,detam,errlimit
  integer(i_kind) i,j,k,lpivot(na),mpivot(na)
  real(r_quad) zero_quad,one_quad
  logical print_verbose

  print_verbose=.false.
  if(verbose)print_verbose=.true.
  errlimit=1000._r_quad
  zero_quad=0._r_quad
  one_quad=1._r_quad

!  compute (A-mu*I)**(-1)

  iret=0
  errormax=zero_quad

  do j=1,na
     do i=1,na
        am(i,j)=a(i,j)
     end do
     am(j,j)=am(j,j)-mu
  end do
  aminv=am
  call iminv_quad(aminv,na,detam,lpivot,mpivot)
  if(detam==zero_quad) then
     iret=1
     return
  end if
  do j=1,na
     do i=1,na
        aminvt(i,j)=aminv(j,i)
     end do
  end do

!   check inverse

  if(check_err) then
     !$omp parallel do schedule(static) private(j,i,k,sum) reduction(max:errormax) if(na>=32)
     do j=1,na
        do i=1,na
           sum=zero_quad
           if(i==j) sum=-one_quad
           do k=1,na
              sum=sum+am(i,k)*aminv(k,j)
           end do
           errormax=max(abs(sum),errormax)
        end do
     end do
     if(print_verbose)write(6,*)' delta in aminv =',errormax
     if(errormax>errlimit) iret=-1
  end if

end subroutine iterative_improvement0

subroutine iterative_improvement(mu,mu_next,aminv,aminvt,bv,bw,na,istop)
!$$$  subprogram documentation block
!                .      .    .                                       .
! subprogram:    iterative_improvement  complete one iteration of inverse iteration
!   prgmmr: parrish        org: np22         date:  2012-12-18
!
! abstract:  Apply one iteration of inverse iteration, producing a new estimate for eigenvalue
!            and eigenvector.
!            
!
! program history log:
!   2012-12-18  parrish
!
!
! usage:
!   input argument list:
!     mu,aminv,aminvt,bv,bw,na
!
!   output argument list:
!     mu_next,bv,bw,istop
!
! attributes:
!   language: f90
!   machine:  ibm RS/6000 SP
!
!$$$ end documentation block

  use m_kinds, only: r_quad,i_kind
  implicit none

  integer(i_kind),intent(in)::na
  integer(i_kind),intent(inout)::istop
  real(r_quad),intent(in)::mu
  real(r_quad),intent(in)::aminv(na,na),aminvt(na,na)
  real(r_quad),intent(inout):: mu_next
  real(r_quad),intent(inout)::bv(na),bw(na)

  real(r_quad) bnextv(na),bnextw(na)
  real(r_quad) factorv,factorw,sumv,sumw
  real(r_quad) zero_quad,half_quad,one_quad,two_quad,tol_quad
  integer(i_kind) i,j

  istop=0
  zero_quad=0.0_r_quad
  half_quad=0.5_r_quad
  one_quad=1.0_r_quad
  two_quad=2.0_r_quad
  tol_quad=10.0_r_quad**(-24)
  bnextv=zero_quad
  bnextw=zero_quad
  do i=1,na
     do j=1,na
        bnextv(i)=bnextv(i)+aminv(i,j)*bv(j)
        bnextw(i)=bnextw(i)+aminvt(i,j)*bw(j)
     end do
  end do

!  compute dot prod of bnext with b

  sumv=zero_quad
  sumw=zero_quad
  do i=1,na
     sumv=sumv+bnextv(i)*bv(i)
     sumw=sumw+bnextw(i)*bw(i)
  end do
  mu_next=mu+half_quad/sumv+half_quad/sumw
  if(two_quad*abs(mu_next-mu)/abs(mu+mu_next) < tol_quad) istop=1
     

!   normalize bnextv and bnextw

  factorv=zero_quad
  factorw=zero_quad
  do i=1,na
     factorv=factorv+bnextv(i)**2
     factorw=factorw+bnextw(i)**2
  end do
  factorv=one_quad/sqrt(factorv)
  factorw=one_quad/sqrt(factorw)
  if(bnextv(1)<zero_quad) factorv=-factorv
  if(bnextw(1)<zero_quad) factorw=-factorw
  do i=1,na
     bv(i)=factorv*bnextv(i)
     bw(i)=factorw*bnextw(i)
  end do

end subroutine iterative_improvement

      subroutine iminv_quad (a,n,d,l,m)                                              
!$$$  subprogram documentation block
!                .      .    .
! subprogram:    iminv    invert a matrix
!
!   prgrmmr:
!
! abstract:      the standard gauss-jordan method is used. the determinant           
!                is also calculated. a determinant of zero indicates that            
!                the matrix is singular.                                             
!                                                                               
! remarks        matrix a must be a general matrix                                   
!
! program history log:
!   2008-06-04  safford -- add subprogram doc block
!   2012-12-18  parrish -- create r_quad precision version
!   2013-01-10  parrish -- change so d is absolute value of determinant and
!                            is bounded by 1e50.  The variable d is only used
!                            in this application if it is exactly zero, so there
!                            is no harm in bounding by a large number.  This was
!                            done to prevent overflow trap in debug mode.
!   2026-12-22  opt     -- reorder matrix-reduction loop to column-major stride-1
!                            and parallelize across OpenMP threads (0-ULP bit-identical).
!
!   input argument list:
!     a - input matrix, destroyed in computation and replaced by resultant inverse
!     n - order of matrix a                                               
!     d - resultant determinant                                           
!     l - work vector of length n                                         
!     m - work vector of length n                                         
!
!   output argument list:
!     a - input matrix, destroyed in computation and replaced by resultant inverse
!
! attributes:
!   language:  f90
!   machine:   ibm RS/6000 SP
!
!$$$ end documentation block

        use m_kinds,only: r_quad,i_kind
        implicit none

        integer(i_kind)             ,intent(in   ) :: n
        integer(i_kind),dimension(n),intent(inout) :: l,m
        real(r_quad)                ,intent(inout) :: d
        real(r_quad),dimension(n*n) ,intent(inout) :: a

        integer(i_kind):: nk,k,j,iz,i,ij
        integer(i_kind):: kj,ik,jr,jq,jk,ki,kk,jp,ji

        real(r_quad):: biga,hold,neg_biga
        real(r_quad):: zero_quad,one_quad
        real(r_quad) dmax
!                                                                               
!        if a double precision version of this routine is desired, the          
!        ! in column 1 should be removed from the double precision              
!        statement which follows.                                               
!                                                                               
!     double precision a, d, biga, hold                                         
!                                                                               
!        the ! must also be removed from double precision statements            
!        appearing in other routines used in conjunction with this              
!        routine.                                                               
!                                                                               
!        the double precision version of this sr........ must also              
!        contain double precision fortran functions.  abs in statemen           
!        10 must be changed to dabs  .                                          
!                                                                               
!        ...............................................................        

         zero_quad=0.0_r_quad
         one_quad=1.0_r_quad
         dmax=(10.0_r_quad)**50
!                                                                               
!        search for largest element                                             
!                                                                               
         d=one_quad
         nk=-n
         do 80 k=1,n
            nk=nk+n
            l(k)=k
            m(k)=k
            kk=nk+k
            biga=a(kk)
            do 20 j=k,n
               iz=n*(j-1)
               do 20 i=k,n
                  ij=iz+i
                  if(abs(biga)<abs(a(ij))) then
                     biga=a(ij)
                     l(k)=i
                     m(k)=j
                  end if
   20       continue
!
!        interchange rows
!
            j=l(k)
            if(j>k) then
               ki=k-n
               do 30 i=1,n
                  ki=ki+n
                  hold=-a(ki)
                  ji=ki-k+j
                  a(ki)=a(ji)
   30             a(ji) =hold
            end if
!
!        interchange columns
!
            i=m(k)
            if(i>k) then
               jp=n*(i-1)
               do 40 j=1,n
                  jk=nk+j
                  ji=jp+j
                  hold=-a(jk)
                  a(jk)=a(ji)
   40             a(ji) =hold
            end if
!
!        divide column by minus pivot (value of pivot element is
!        contained in biga)
!
            if(biga==zero_quad) then
               d=zero_quad
               return
            end if
            neg_biga=-biga
            do 55 i=1,n
               if(i/=k) then
                  ik=nk+i
                  a(ik)=a(ik)/neg_biga
               end if
   55       continue
!
!        reduce matrix
!
            !$omp parallel do schedule(static) private(j,i,iz,ij,ik,kj,hold) if(n>=32)
            do j=1,n
               if(j/=k) then
                  iz=n*(j-1)
                  kj=iz+k
                  hold=a(kj)
                  do i=1,n
                     if(i/=k) then
                        ij=iz+i
                        ik=nk+i
                        a(ij)=a(ik)*hold+a(ij)
                     end if
                  end do
               end if
            end do
!
!        divide row by pivot
!
            kj=k-n
            do 75 j=1,n
               kj=kj+n
               if(j/=k) a(kj)=a(kj)/biga
   75       continue
!
!        product of pivots
!
            d=min(dmax,abs(d*biga))
!
!        replace pivot by reciprocal
!
            a(kk)=one_quad/biga
   80    continue
!
!        final row and column interchange
!
         k=n
         do 
            k=(k-1)
            if(k<=0) exit
            i=l(k)
            if(i>k) then
               jq=n*(k-1)
               jr=n*(i-1)
               do 110 j=1,n
                  jk=jq+j
                  hold=a(jk)
                  ji=jr+j
                  a(jk)=-a(ji)
                  a(ji) =hold
  110          continue
            end if
            j=m(k)
            if(j>k) then
               ki=k-n
               do 130 i=1,n
                  ki=ki+n
                  hold=a(ki)
                  ji=ki-k+j
                  a(ki)=-a(ji)
                  a(ji) =hold
  130          continue
            end if
         end do
         return
      end subroutine iminv_quad
