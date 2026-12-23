!>@file   t_ctl_data_circles.f90
!!        module t_ctl_data_circles
!!
!! @author H. Matsui
!! @date   Programmed in 2012
!!
!!
!>@brief control date for data ouput on circles
!!
!!@verbatim
!!      subroutine alloc_mid_equator_controls(num, mid_eq_ctls)
!!        integer(kind = kint), intent(in) :: num
!!        type(mid_equator_controls), intent(inout) :: mid_eq_ctls
!!      subroutine dealloc_mid_equator_controls(mid_eq_ctls)
!!        type(mid_equator_controls), intent(inout) :: mid_eq_ctls
!!
!!      subroutine init_mid_equator_ctls_labels(hd_block, mid_eq_ctls)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(mid_equator_controls), intent(inout) :: mid_eq_ctls
!!      subroutine dup_mid_equator_ctls_list(ist_org, ist_new, nitem,   &
!!     &                                     org_meq_ctls, new_meq_ctls)
!!        integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
!!        type(mid_equator_controls), intent(in) ::    org_meq_ctls
!!        type(mid_equator_controls), intent(inout) :: new_meq_ctls
!! -----------------------------------------------------------------
!!
!!      control block for pickup spherical harmonics
!!
!!  array fields_on_circle_ctl
!!    begin fields_on_circle_ctl
!!      field_on_circle_prefix         'monitor/dbench_field'
!!      spectr_on_circle_prefix        'monitor/dbench_spectr'
!!      field_on_circle_format         'gzip'
!!
!!      pick_circle_coord_ctl         spherical
!!      nphi_mid_eq_ctl               500
!!      pick_cylindrical_radius_ctl   0.75
!!      pick_vertical_position_ctl    0.6
!!    end fields_on_circle_ctl
!!  end array fields_on_circle_ctl
!!
!! -----------------------------------------------------------------
!!@endverbatim
!
      module t_ctl_data_circles
!
      use m_precision
!
      use t_read_control_elements
      use t_ctl_data_mid_equator
      use skip_comment_f
!
      implicit  none
!
!
      type mid_equator_controls
!>        Control block name
        character(len = kchara) :: block_name = 'isosurface_ctl'
!>        # of Structure for parameters at mid-depth in equator
        integer(kind = kint) :: num_meq_ctl = 0
!>        file name for parameters at mid-depth in equator
        character(len = kchara), allocatable :: fname_meq_ctl(:)
!>        Structure for parameters at mid-depth in equator
        type(mid_equator_control), allocatable :: meq_ctl(:)
      end type mid_equator_controls
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine alloc_mid_equator_controls(num, mid_eq_ctls)
!
      integer(kind = kint), intent(in) :: num
      type(mid_equator_controls), intent(inout) :: mid_eq_ctls
!
      mid_eq_ctls%num_meq_ctl = num
      allocate(mid_eq_ctls%meq_ctl(mid_eq_ctls%num_meq_ctl))
      allocate(mid_eq_ctls%fname_meq_ctl(mid_eq_ctls%num_meq_ctl))
!
      end subroutine alloc_mid_equator_controls
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_mid_equator_controls(mid_eq_ctls)
!
      type(mid_equator_controls), intent(inout) :: mid_eq_ctls
!
      integer(kind = kint) :: i
!
      if(allocated(mid_eq_ctls%meq_ctl) .eqv. .FALSE.) return
!
      do i = 1, mid_eq_ctls%num_meq_ctl
        call reset_mid_equator_control(mid_eq_ctls%meq_ctl(i))
      end do
      deallocate(mid_eq_ctls%meq_ctl, mid_eq_ctls%fname_meq_ctl)
      mid_eq_ctls%num_meq_ctl = 0
!
      end subroutine dealloc_mid_equator_controls
!
!  ---------------------------------------------------------------------
!
      subroutine init_mid_equator_ctls_labels(hd_block, mid_eq_ctls)
!
      character(len=kchara), intent(in) :: hd_block
      type(mid_equator_controls), intent(inout) :: mid_eq_ctls
!
      mid_eq_ctls%num_meq_ctl = 0
      mid_eq_ctls%block_name = hd_block
!
      end subroutine init_mid_equator_ctls_labels
!
!  ---------------------------------------------------------------------
!
      subroutine dup_mid_equator_ctls_list(ist_org, ist_new, nitem,     &
     &                                     org_meq_ctls, new_meq_ctls)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(mid_equator_controls), intent(in) ::    org_meq_ctls
      type(mid_equator_controls), intent(inout) :: new_meq_ctls
!
      integer(kind = kint) :: i
!
      do i = 1, nitem
        call dup_mid_equator_control(org_meq_ctls%meq_ctl(ist_org+i),   &
                                     new_meq_ctls%meq_ctl(ist_new+i))
        new_meq_ctls%fname_meq_ctl(ist_new+i)                           &
     &                        = org_meq_ctls%fname_meq_ctl(ist_org+i)
      end do
!
      end subroutine dup_mid_equator_ctls_list
!
!  ---------------------------------------------------------------------
!
      end module t_ctl_data_circles
