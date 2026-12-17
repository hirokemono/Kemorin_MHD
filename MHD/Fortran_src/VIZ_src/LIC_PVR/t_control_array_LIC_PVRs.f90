!>@file   t_control_array_LIC_PVRs.f90
!!@brief  module t_control_array_LIC_PVRs
!!
!!@author  H. Matsui
!!@date Programmed in July, 2006
!
!>@brief structure of control data for multiple PVRs
!!
!!@verbatim
!!      subroutine alloc_lic_pvr_ctl_struct(lic_pvr_ctls)
!!      subroutine dealloc_lic_pvr_ctl_struct(lic_pvr_ctls)
!!      subroutine init_lic_pvr_ctl_struct(hd_lic_pvr_ctl, lic_pvr_ctls)
!!        integer(kind = kint), intent(in) :: num
!!        character(len = kchara), intent(in) :: hd_lic_pvr_ctl
!!        type(lic_rendering_controls), intent(inout) :: lic_pvr_ctls
!!      subroutine dup_lic_pvr_ctls_list(ist_org, ist_new, nitem,       &
!!     &                                 org_lics_c, new_lics_c)
!!        integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
!!        type(lic_rendering_controls), intent(in) ::    org_lics_c
!!        type(lic_rendering_controls), intent(inout) :: new_lics_c
!!
!!      subroutine add_fields_4_pvrs_to_fld_ctl(pvr_ctl, field_ctl)
!!        type(lic_rendering_controls), intent(in) :: lic_pvr_ctls
!!        type(ctl_array_c3), intent(inout) :: field_ctl
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!  array LIC_rendering
!!    file LIC_rendering    control_LIC
!!
!!    begin LIC_rendering
!!      updated_sign         go
!!      lic_file_prefix      pvr_temp
!!      lic_output_format    PNG
!!      monitoring_mode      YES
!!
!!      begin LIC_ctl
!!          ...
!!      end LIC_ctl
!!
!!      file rendering_ctl     ctl_lic_rendering
!!      begin rendering_ctl
!!         ...
!!      end rendering_ctl
!!    end LIC_rendering
!!  end array LIC_rendering
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module t_control_array_LIC_PVRs
!
      use m_precision
!
      use m_machine_parameter
      use t_control_data_LIC_PVR
!
      implicit  none
!
!>      Structure of PVR control array
      type lic_rendering_controls
!>        Control block name
        character(len = kchara) :: block_name = 'LIC_rendering'
!
!>        Number of LIC controls
        integer(kind = kint) :: num_lic_ctl = 0
!>        LIC control structures
        character(len = kchara), allocatable :: fname_lic_pvr(:)
!>        LIC control file name
        type(lic_pvr_control), allocatable :: lic_pvr_c(:)
      end type lic_rendering_controls
!
!   --------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_lic_pvr_ctl_struct(num, lic_pvr_ctls)
!
      integer(kind = kint), intent(in) :: num
      type(lic_rendering_controls), intent(inout) :: lic_pvr_ctls
!
!
      lic_pvr_ctls%num_lic_ctl = num
      allocate(lic_pvr_ctls%fname_lic_pvr(lic_pvr_ctls%num_lic_ctl))
      allocate(lic_pvr_ctls%lic_pvr_c(lic_pvr_ctls%num_lic_ctl))
!
      end subroutine alloc_lic_pvr_ctl_struct
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_lic_pvr_ctl_struct(lic_pvr_ctls)
!
      type(lic_rendering_controls), intent(inout) :: lic_pvr_ctls
!
      integer(kind = kint) :: i
!
!
      if(allocated(lic_pvr_ctls%fname_lic_pvr)) then
        do i = 1, lic_pvr_ctls%num_lic_ctl
          call dealloc_lic_pvr_control(lic_pvr_ctls%lic_pvr_c(i))
        end do
!
        deallocate(lic_pvr_ctls%lic_pvr_c, lic_pvr_ctls%fname_lic_pvr)
      end if
      lic_pvr_ctls%num_lic_ctl = 0
!
      end subroutine dealloc_lic_pvr_ctl_struct
!
!  ---------------------------------------------------------------------
!
      subroutine init_lic_pvr_ctl_struct(hd_lic_pvr_ctl, lic_pvr_ctls)
!
      character(len = kchara), intent(in) :: hd_lic_pvr_ctl
      type(lic_rendering_controls), intent(inout) :: lic_pvr_ctls
!
!
      lic_pvr_ctls%block_name =  hd_lic_pvr_ctl
      lic_pvr_ctls%num_lic_ctl = 0
!
      end subroutine init_lic_pvr_ctl_struct
!
!  ---------------------------------------------------------------------
!
      subroutine dup_lic_pvr_ctls_list(ist_org, ist_new, nitem,         &
     &                                 org_lics_c, new_lics_c)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(lic_rendering_controls), intent(in) ::    org_lics_c
      type(lic_rendering_controls), intent(inout) :: new_lics_c
!
      integer(kind = kint) :: i
!
      do i = 1, nitem
        call dup_lic_pvr_ctl_data(org_lics_c%lic_pvr_c(ist_org+i),      &
                                  new_lics_c%lic_pvr_c(ist_new+i))
        new_lics_c%fname_lic_pvr(ist_new+i)                             &
     &                  = org_lics_c%fname_lic_pvr(ist_org+i)
      end do
!
      end subroutine dup_lic_pvr_ctls_list
!
!  ---------------------------------------------------------------------
!
      end module t_control_array_LIC_PVRs
