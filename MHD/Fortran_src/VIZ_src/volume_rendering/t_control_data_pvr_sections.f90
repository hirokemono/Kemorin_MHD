!>@file   t_control_data_pvr_sections.f90
!!@brief  module t_control_data_pvr_sections
!!
!!@author H. Matsui
!!@date Programmed in 2006
!
!> @brief control data for parallel volume rendering
!!
!!@verbatim
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      subroutine alloc_pvr_sections_ctl(num, pvr_scts_c)
!!      subroutine dealloc_pvr_sections_ctl(pvr_scts_c)
!!      subroutine init_pvr_sections_ctl(hd_block, pvr_scts_c)
!!        integer(kind = kint), intent(in) :: num
!!        type(pvr_sections_ctl), intent(inout) :: pvr_scts_c
!!      subroutine dup_pvr_section_ctls_list(ist_org, ist_new, nitem,   &
!!     &                                     org_pvr_sect_c,            &
!!     &                                     new_pvr_sect_c)
!!        integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
!!        type(pvr_sections_ctl), intent(in) ::    org_pvr_sect_c
!!        type(pvr_sections_ctl), intent(inout) :: new_pvr_sect_c
!!
!!      subroutine dup_all_pvr_sections_ctl(org_pvr_scts_c,             &
!!     &                                    new_pvr_scts_c)
!!        type(pvr_sections_ctl), intent(in)                            &
!!     &                       :: org_pvr_sect_c(num_pvr_sect)
!!        type(pvr_sections_ctl), intent(inout)                         &
!!     &                       :: new_pvr_sect_c(num_pvr_sect)
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!  array section_ctl
!!    file surface_define     ctl_psf_eq
!!    begin surface_define
!!      ...
!!    end surface_define
!!
!!    opacity_ctl       0.9
!!  end array section_ctl
!!!
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module t_control_data_pvr_sections
!
      use m_precision
      use m_constants
!
      use m_machine_parameter
      use t_read_control_elements
      use t_control_data_4_psf_def
      use t_control_array_real
      use t_control_array_character
      use t_control_array_chara2real
      use t_ctl_data_pvr_section
      use skip_comment_f
!
      implicit  none
!
!
      type pvr_sections_ctl
!>        Control block name
        character(len = kchara) :: block_name = 'section_ctl'
!>        Control block counter
        integer(kind = kint) :: num_pvr_sect_ctl = 0
!>        External section control file names
        character(len = kchara), allocatable :: fname_pvr_sect(:)
!>        Control block array
        type(pvr_section_ctl), allocatable :: pvr_sect_ctl(:)
      end type pvr_sections_ctl
!
      private :: dup_pvr_section_ctl
!
!  ---------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine dealloc_pvr_sections_ctl(pvr_scts_c)
!
      type(pvr_sections_ctl), intent(inout) :: pvr_scts_c
!
      integer(kind = kint) :: i
!
     if(allocated(pvr_scts_c%pvr_sect_ctl) .eqv. .FALSE.) return
!
      do i = 1, pvr_scts_c%num_pvr_sect_ctl
        call dealloc_pvr_section_ctl(pvr_scts_c%pvr_sect_ctl(i))
      end do
      deallocate(pvr_scts_c%pvr_sect_ctl)
      deallocate(pvr_scts_c%fname_pvr_sect)
!
      pvr_scts_c%num_pvr_sect_ctl = 0
!
      end subroutine dealloc_pvr_sections_ctl
!
! -----------------------------------------------------------------------
!
      subroutine alloc_pvr_sections_ctl(num, pvr_scts_c)
!
      integer(kind = kint), intent(in) :: num
      type(pvr_sections_ctl), intent(inout) :: pvr_scts_c
!
!
      pvr_scts_c%num_pvr_sect_ctl = num
      allocate(pvr_scts_c%fname_pvr_sect(pvr_scts_c%num_pvr_sect_ctl))
      allocate(pvr_scts_c%pvr_sect_ctl(pvr_scts_c%num_pvr_sect_ctl))
!
      end subroutine alloc_pvr_sections_ctl
!
! -----------------------------------------------------------------------
!
      subroutine init_pvr_sections_ctl(hd_block, pvr_scts_c)
!
      character(len=kchara), intent(in) :: hd_block
      type(pvr_sections_ctl), intent(inout) :: pvr_scts_c
!
      pvr_scts_c%num_pvr_sect_ctl = 0
      pvr_scts_c%block_name = hd_block
!
      end subroutine init_pvr_sections_ctl
!
! -----------------------------------------------------------------------
!
      subroutine dup_pvr_section_ctls_list(ist_org, ist_new, nitem,     &
     &                                     org_pvr_scts_c,              &
     &                                     new_pvr_scts_c)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(pvr_sections_ctl), intent(in) ::    org_pvr_scts_c
      type(pvr_sections_ctl), intent(inout) :: new_pvr_scts_c
!
      integer(kind = kint) :: i, i_org, i_new
!
      do i = 1, nitem
        i_org = ist_org + i
        i_new = ist_new + i
        call dup_pvr_section_ctl(org_pvr_scts_c%pvr_sect_ctl(i_org),    &
                                 new_pvr_scts_c%pvr_sect_ctl(i_new))
        new_pvr_scts_c%fname_pvr_sect(i_new)                            &
     &                         = org_pvr_scts_c%fname_pvr_sect(i_org)
      end do
!
      end subroutine dup_pvr_section_ctls_list
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine dup_all_pvr_sections_ctl(org_pvr_scts_c,               &
     &                                    new_pvr_scts_c)
!
      type(pvr_sections_ctl), intent(in) :: org_pvr_scts_c
      type(pvr_sections_ctl), intent(inout) :: new_pvr_scts_c
!
      integer(kind = kint) :: i
!
      new_pvr_scts_c%block_name =       org_pvr_scts_c%block_name
      call alloc_pvr_sections_ctl(org_pvr_scts_c%num_pvr_sect_ctl,      &
     &                            new_pvr_scts_c)
!
      do i = 1, org_pvr_scts_c%num_pvr_sect_ctl
        call dup_pvr_section_ctl(org_pvr_scts_c%pvr_sect_ctl(i),        &
     &                           new_pvr_scts_c%pvr_sect_ctl(i))
        new_pvr_scts_c%fname_pvr_sect(i)                                &
     &                         = org_pvr_scts_c%fname_pvr_sect(i)
      end do
!
      end subroutine dup_all_pvr_sections_ctl
!
!  ---------------------------------------------------------------------
!
      end module t_control_data_pvr_sections
