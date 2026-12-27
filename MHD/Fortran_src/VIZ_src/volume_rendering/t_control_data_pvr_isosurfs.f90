!>@file   t_control_data_pvr_isosurfs.f90
!!@brief  module t_control_data_pvr_isosurfs
!!
!!@author H. Matsui
!!@date Programmed in 2006
!
!> @brief control data for parallel volume rendering
!!
!!@verbatim
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      subroutine alloc_pvr_isosurfs_ctl(pvr_isos_c)
!!      subroutine dealloc_pvr_isosurfs_ctl(pvr_isos_c)
!!      subroutine init_pvr_isosurfs_ctl(hd_block, pvr_isos_c)
!!         type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine dup_pvr_isosurfs_ctl(ist_org, ist_new, nitem,        &
!!     &                                org_pvr_isos_c, new_pvr_isos_c)
!!      subroutine dup_all_pvr_isosurfs_ctl(org_pvr_isos_c,             &
!!     &                                    new_pvr_isos_c)
!!        integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
!!        type(pvr_isosurfs_ctl), intent(in) :: org_pvr_iso_c
!!        type(pvr_isosurfs_ctl), intent(inout) :: new_pvr_isos_c
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!  array isosurface_ctl
!!    begin isosurface_ctl
!!      isosurf_value       0.3
!!      opacity_ctl         0.9
!!      surface_direction   normal
!!    end isosurface_ctl
!!     ...
!!  end array isosurface_ctl
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module t_control_data_pvr_isosurfs
!
      use m_precision
!
      use m_machine_parameter
      use t_read_control_elements
      use t_control_array_character
      use t_control_array_real
      use t_ctl_data_pvr_isosurface
      use skip_comment_f
!
      implicit  none
!
!
      type pvr_isosurfs_ctl
!>        Control block name
        character(len = kchara) :: block_name = 'isosurface_ctl'
!>        Number of isosurfaces in PVR
        integer(kind = kint) :: num_pvr_iso_ctl = 0
!>        Control block file name
        character(len = kchara), allocatable                            &
     &                          :: fname_pvr_isosurf_ctl(:)
!>        isosurfaces controls in PVR
        type(pvr_isosurf_ctl), allocatable :: pvr_iso_ctl(:)
      end type pvr_isosurfs_ctl
!
      private :: reset_pvr_isosurfs_ctl
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_pvr_isosurfs_ctl(pvr_isos_c)
!
      type(pvr_isosurfs_ctl), intent(inout) :: pvr_isos_c
!
!
      if(allocated(pvr_isos_c%pvr_iso_ctl)) then
        call reset_pvr_isosurfs_ctl(pvr_isos_c)
        deallocate(pvr_isos_c%pvr_iso_ctl)
        deallocate(pvr_isos_c%fname_pvr_isosurf_ctl)
      end if
!
      pvr_isos_c%num_pvr_iso_ctl = 0
!
      end subroutine dealloc_pvr_isosurfs_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_pvr_isosurfs_ctl(num, pvr_isos_c)
!
      integer(kind = kint), intent(in) :: num
      type(pvr_isosurfs_ctl), intent(inout) :: pvr_isos_c
!
!
      pvr_isos_c%num_pvr_iso_ctl = num
      allocate(pvr_isos_c%fname_pvr_isosurf_ctl(num))
      allocate(pvr_isos_c%pvr_iso_ctl(num))
      call reset_pvr_isosurfs_ctl(pvr_isos_c)
!
      end subroutine alloc_pvr_isosurfs_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine init_pvr_isosurfs_ctl(hd_block, pvr_isos_c)
!
      character(len=kchara), intent(in) :: hd_block
      type(pvr_isosurfs_ctl), intent(inout) :: pvr_isos_c
!
!
      pvr_isos_c%block_name = hd_block
      pvr_isos_c%num_pvr_iso_ctl = 0
!
      end subroutine init_pvr_isosurfs_ctl
!
! -----------------------------------------------------------------------
!
      subroutine dup_pvr_isosurfs_ctl(ist_org, ist_new, nitem,          &
     &                                org_pvr_isos_c, new_pvr_isos_c)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(pvr_isosurfs_ctl), intent(in) ::    org_pvr_isos_c
      type(pvr_isosurfs_ctl), intent(inout) :: new_pvr_isos_c
!
      integer(kind = kint) :: i, i_org, i_new
!
      do i = 1, nitem
        i_org = ist_org + i
        i_new = ist_new + i
        call dup_pvr_isosurface_ctl(org_pvr_isos_c%pvr_iso_ctl(i_org),  &
                                    new_pvr_isos_c%pvr_iso_ctl(i_new))
        new_pvr_isos_c%fname_pvr_isosurf_ctl(i_new)                     &
     &                   = org_pvr_isos_c%fname_pvr_isosurf_ctl(i_org)
      end do
!
      end subroutine dup_pvr_isosurfs_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine dup_all_pvr_isosurfs_ctl(org_pvr_isos_c,               &
     &                                    new_pvr_isos_c)
!
      type(pvr_isosurfs_ctl), intent(in) :: org_pvr_isos_c
      type(pvr_isosurfs_ctl), intent(inout) :: new_pvr_isos_c
!
      integer(kind = kint) :: i
!
!
      new_pvr_isos_c%block_name = org_pvr_isos_c%block_name
      call alloc_pvr_isosurfs_ctl(org_pvr_isos_c%num_pvr_iso_ctl,       &
     &                            new_pvr_isos_c)
      do i = 1, org_pvr_isos_c%num_pvr_iso_ctl
        call dup_pvr_isosurface_ctl(org_pvr_isos_c%pvr_iso_ctl(i),      &
     &                              new_pvr_isos_c%pvr_iso_ctl(i))
      end do
!
      end subroutine dup_all_pvr_isosurfs_ctl
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine reset_pvr_isosurfs_ctl(pvr_isos_ctl)
!
      type(pvr_isosurfs_ctl), intent(inout) :: pvr_isos_ctl
!
      integer(kind = kint) :: i
!
      do i = 1, pvr_isos_ctl%num_pvr_iso_ctl
        call reset_pvr_isosurface_ctl(pvr_isos_ctl%pvr_iso_ctl(i))
      end do
!
      end subroutine reset_pvr_isosurfs_ctl
!
!  ---------------------------------------------------------------------
!
      end module t_control_data_pvr_isosurfs
