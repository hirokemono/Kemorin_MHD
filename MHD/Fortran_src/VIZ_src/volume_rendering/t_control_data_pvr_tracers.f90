!>@file   t_control_data_pvr_tracers.f90
!!@brief  module t_control_data_pvr_tracers
!!
!!@author H. Matsui
!!@date Programmed in 2006
!
!> @brief control data for parallel volume rendering
!!
!!@verbatim
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      subroutine alloc_pvr_tracers_ctl(num, pvr_tracers_c)
!!      subroutine dealloc_pvr_tracers_ctl(pvr_tracers_c)
!!      subroutine init_pvr_tracerss_ctl(hd_block, pvr_tracers_c)
!!        integer(kind = kint), intent(in) :: num
!!         character(len=kchara), intent(in) :: hd_block
!!        type(pvr_tracers_ctl), intent(inout) :: pvr_tracers_c
!!
!!      subroutine dup_pvr_tracers_ctl(org_pvr_trcs_c, new_pvr_trcs_c)
!!        type(pvr_tracers_ctl), intent(in) :: org_pvr_trcs_c
!!        type(pvr_tracers_ctl), intent(inout) :: new_pvr_trcs_c
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!    begin isosurface_ctl
!!      tracer_file_prefix       tracer_out
!!
!!      tracer_increment          10
!!      rendering_radius          3.0e-3
!!
!!      color_mode_ctl      'single_color' or 'colormap'
!!      RGB_color_ctl       0.7   0.2   0.3
!!      opacity_ctl         0.9
!!    end isosurface_ctl
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module t_control_data_pvr_tracers
!
      use m_precision
!
      use m_constants
      use m_machine_parameter
      use t_read_control_elements
      use t_control_array_character
      use t_control_array_real
      use t_ctl_data_pvr_tracer
      use skip_comment_f
!
      implicit  none
!
!
      type pvr_tracers_ctl
!>        Control block name
        character(len = kchara) :: block_name = 'tracers_ctl'
!>        structures for tracer controls
        integer(kind = kint) :: num_pvr_tracer_ctl = 0
!>        external file name for tracer controls
        character(len = kchara), allocatable :: fname_pvr_trc_ctl(:)
!>        structures for tracer controls
        type(pvr_tracer_ctl), allocatable :: pvr_trc_c(:)
      end type pvr_tracers_ctl
!
      private :: reset_pvr_tracers_ctl
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_pvr_tracers_ctl(pvr_tracers_c)
!
      type(pvr_tracers_ctl), intent(inout) :: pvr_tracers_c
!
!
      if(allocated(pvr_tracers_c%pvr_trc_c)) then
        call reset_pvr_tracers_ctl(pvr_tracers_c)
        deallocate(pvr_tracers_c%pvr_trc_c)
        deallocate(pvr_tracers_c%fname_pvr_trc_ctl)
      end if
!
      pvr_tracers_c%num_pvr_tracer_ctl = 0
!
      end subroutine dealloc_pvr_tracers_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_pvr_tracers_ctl(num, pvr_tracers_c)
!
      integer(kind = kint), intent(in) :: num
      type(pvr_tracers_ctl), intent(inout) :: pvr_tracers_c
!
      pvr_tracers_c%num_pvr_tracer_ctl = num
      allocate(pvr_tracers_c%fname_pvr_trc_ctl(num))
      allocate(pvr_tracers_c%pvr_trc_c(num))
      call reset_pvr_tracers_ctl(pvr_tracers_c)
!
      end subroutine alloc_pvr_tracers_ctl
!
! -----------------------------------------------------------------------
!
      subroutine init_pvr_tracerss_ctl(hd_block, pvr_tracers_c)
!
      character(len=kchara), intent(in) :: hd_block
      type(pvr_tracers_ctl), intent(inout) :: pvr_tracers_c
!
!
      pvr_tracers_c%block_name = hd_block
      pvr_tracers_c%num_pvr_tracer_ctl = 0
!
      end subroutine init_pvr_tracerss_ctl
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine dup_pvr_tracers_ctl(ist_org, ist_new, nitem,           &
     &                               org_pvr_trcs_c, new_pvr_trcs_c)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(pvr_tracers_ctl), intent(in) :: org_pvr_trcs_c
      type(pvr_tracers_ctl), intent(inout) :: new_pvr_trcs_c
!
      integer(kind = kint) :: i
!
!
      do i = 1, nitem
        call dup_pvr_tracer_ctl(org_pvr_trcs_c%pvr_trc_c(i+ist_org),    &
     &                          new_pvr_trcs_c%pvr_trc_c(i+ist_new))
        new_pvr_trcs_c%fname_pvr_trc_ctl(i+ist_new)                     &
     &                = org_pvr_trcs_c%fname_pvr_trc_ctl(i+ist_org)
      end do
!
      end subroutine dup_pvr_tracers_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine dup_all_pvr_tracers_ctl(org_pvr_trcs_c,                &
     &                                   new_pvr_trcs_c)
!
      type(pvr_tracers_ctl), intent(in) :: org_pvr_trcs_c
      type(pvr_tracers_ctl), intent(inout) :: new_pvr_trcs_c
!
!
      new_pvr_trcs_c%block_name = org_pvr_trcs_c%block_name
      call alloc_pvr_tracers_ctl(org_pvr_trcs_c%num_pvr_tracer_ctl,     &
     &                           new_pvr_trcs_c)
      call dup_pvr_tracers_ctl(izero, izero,                            &
     &                         org_pvr_trcs_c%num_pvr_tracer_ctl,       &
     &                         org_pvr_trcs_c, new_pvr_trcs_c)
!
      end subroutine dup_all_pvr_tracers_ctl
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine reset_pvr_tracers_ctl(pvr_isos_ctl)
!
      type(pvr_tracers_ctl), intent(inout) :: pvr_isos_ctl
!
      integer(kind = kint) :: i
!
      do i = 1, pvr_isos_ctl%num_pvr_tracer_ctl
        call reset_pvr_tracer_ctl(pvr_isos_ctl%pvr_trc_c(i))
      end do
!
      end subroutine reset_pvr_tracers_ctl
!
!  ---------------------------------------------------------------------
!
      end module t_control_data_pvr_tracers
