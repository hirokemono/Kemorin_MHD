!>@file   t_control_data_pvrs.f90
!!@brief  module t_control_data_pvrs
!!
!!@author  H. Matsui
!!@date Programmed in July, 2006
!
!>@brief structure of control data for multiple PVRs
!!
!!@verbatim
!!      subroutine alloc_pvr_ctl_struct(pvr_ctls)
!!      subroutine dealloc_pvr_ctl_struct(pvr_ctls)
!!      subroutine init_pvr_ctls_labels(hd_pvr_ctl, pvr_ctls)
!!        integer(kind = kint), intent(in) :: num
!!        character(len = kchara), intent(in) :: hd_pvr_ctl
!!        type(volume_rendering_controls), intent(inout) :: pvr_ctls
!!      subroutine dup_pvr_controls_list(ist_org, ist_new, nitem,       &
!!     &                                 org_pvrs_c, new_pvrs_c)
!!        integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
!!        type(volume_rendering_controls), intent(in) ::    org_pvrs_c
!!        type(volume_rendering_controls), intent(inout) :: new_pvrs_c
!!
!!      subroutine add_fields_4_pvrs_to_fld_ctl(pvr_ctl, field_ctl)
!!        type(volume_rendering_controls), intent(in) :: pvr_ctls
!!        type(ctl_array_c3), intent(inout) :: field_ctl
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!    array  volume_rendering  1
!!      file  volume_rendering  'ctl_pvr_temp'
!!    end array volume_rendering
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module t_control_data_pvrs
!
      use m_precision
!
      use m_machine_parameter
      use t_control_data_4_pvr
!
      implicit  none
!
!>      Structure of PVR control array
      type volume_rendering_controls
!>        Control block name
        character(len = kchara) :: block_name = 'volume_rendering'
!
!>        Number of PVR controls
        integer(kind = kint) :: num_pvr_ctl = 0
!>        PVR control structures
        character(len = kchara), allocatable :: fname_pvr_ctl(:)
!>        PVR control file name
        type(pvr_parameter_ctl), allocatable :: pvr_ctl_type(:)
      end type volume_rendering_controls
!
!   --------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_pvr_ctl_struct(num, pvr_ctls)
!
      integer(kind = kint), intent(in) :: num
      type(volume_rendering_controls), intent(inout) :: pvr_ctls
!
!
      pvr_ctls%num_pvr_ctl = num
      allocate(pvr_ctls%fname_pvr_ctl(pvr_ctls%num_pvr_ctl))
      allocate(pvr_ctls%pvr_ctl_type(pvr_ctls%num_pvr_ctl))
!
      end subroutine alloc_pvr_ctl_struct
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_pvr_ctl_struct(pvr_ctls)
!
      type(volume_rendering_controls), intent(inout) :: pvr_ctls
!
      integer(kind = kint) :: i
!
!
      if(allocated(pvr_ctls%fname_pvr_ctl)) then
        do i = 1, pvr_ctls%num_pvr_ctl
          call deallocate_cont_dat_pvr(pvr_ctls%pvr_ctl_type(i))
        end do
!
        deallocate(pvr_ctls%pvr_ctl_type, pvr_ctls%fname_pvr_ctl)
      end if
      pvr_ctls%num_pvr_ctl = 0
!
      end subroutine dealloc_pvr_ctl_struct
!
!  ---------------------------------------------------------------------
!
      subroutine init_pvr_ctls_labels(hd_pvr_ctl, pvr_ctls)
!
      character(len = kchara), intent(in) :: hd_pvr_ctl
      type(volume_rendering_controls), intent(inout) :: pvr_ctls
!
!
      pvr_ctls%block_name =  hd_pvr_ctl
      pvr_ctls%num_pvr_ctl = 0
!
      end subroutine init_pvr_ctls_labels
!
!  ---------------------------------------------------------------------
!
      subroutine dup_pvr_controls_list(ist_org, ist_new, nitem,         &
     &                                 org_pvrs_c, new_pvrs_c)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(volume_rendering_controls), intent(in) ::    org_pvrs_c
      type(volume_rendering_controls), intent(inout) :: new_pvrs_c
!
      integer(kind = kint) :: i
!
      do i = 1, nitem
        call dup_pvr_ctl(org_pvrs_c%pvr_ctl_type(ist_org+i),            &
                         new_pvrs_c%pvr_ctl_type(ist_new+i))
        new_pvrs_c%fname_pvr_ctl(ist_new+i)                             &
     &                  = org_pvrs_c%fname_pvr_ctl(ist_org+i)
      end do
!
      end subroutine dup_pvr_controls_list
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine add_fields_4_pvrs_to_fld_ctl(pvr_ctls, field_ctl)
!
      use t_control_array_character3
!
      type(volume_rendering_controls), intent(in) :: pvr_ctls
      type(ctl_array_c3), intent(inout) :: field_ctl
!
      integer(kind = kint) :: i_pvr
!
!
      do i_pvr = 1, pvr_ctls%num_pvr_ctl
        call add_field_4_pvr_to_fld_ctl                                 &
     &     (pvr_ctls%pvr_ctl_type(i_pvr), field_ctl)
      end do
!
      end subroutine add_fields_4_pvrs_to_fld_ctl
!
!  ---------------------------------------------------------------------
!
      end module t_control_data_pvrs
