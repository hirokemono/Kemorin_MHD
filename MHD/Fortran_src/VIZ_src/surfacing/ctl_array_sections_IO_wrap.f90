!>@file   ctl_array_sections_IO_wrap.f90
!!@brief  module ctl_array_sections_IO_wrap
!!
!!@date  Programmed by H.Matsui in Dec. 2026
!
!>@brief control data for cross sections
!!
!!@verbatim
!!@endverbatim
      module ctl_array_sections_IO_wrap
!
      use iso_c_binding
      use m_precision
!
      use m_machine_parameter
      use t_control_data_sections
!
      implicit  none
!
      private :: num_psf_ctl_c
      private :: alloc_psf_ctl_stract_c
      private :: dealloc_psf_ctl_stract_c
      private :: init_one_psf_ctl_c
      private :: dup_ctls_4_psf_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine append_section_control(idx_in, hd_block, psf_ctls)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(section_controls), intent(inout), target :: psf_ctls
!
      type(section_controls), target :: tmp_psfs
!
      call append_control_item_in_array(idx_in, hd_block,               &
     &                                c_loc(psf_ctls), c_loc(tmp_psfs), &
     &                                num_psf_ctl_c,                    &
     &                                alloc_psf_ctl_stract_c,           &
     &                                dealloc_psf_ctl_stract_c,         &
     &                                init_one_psf_ctl_c,               &
     &                                dup_ctls_4_psf_c)
!
      end subroutine append_section_control
!
! -----------------------------------------------------------------------
!
      subroutine delete_section_control(idx_in, psf_ctls)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      type(section_controls), intent(inout), target :: psf_ctls
!
      type(section_controls), target :: tmp_psfs
!
      call delete_control_item_in_array(idx_in, c_loc(psf_ctls),        &
     &                                  c_loc(tmp_psfs),                &
     &                                  num_psf_ctl_c,                  &
     &                                  alloc_psf_ctl_stract_c,         &
     &                                  dealloc_psf_ctl_stract_c,       &
     &                                  dup_ctls_4_psf_c)
!
      end subroutine delete_section_control
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      function num_psf_ctl_c(blk_ptr)
!
      integer(kind = kint) :: num_psf_ctl_c
      type(c_ptr) :: blk_ptr
      type(section_controls), pointer :: psf_ctls
!
      call c_f_pointer(blk_ptr, psf_ctls)
      num_psf_ctl_c = psf_ctls%num_psf_ctl
!
      end function num_psf_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_psf_ctl_stract_c(nitem, blk_ptr)
!
      integer(kind = kint), intent(in) :: nitem
      type(c_ptr) :: blk_ptr
!
      type(section_controls), pointer :: psf_ctls
!
      call c_f_pointer(blk_ptr, psf_ctls)
      call alloc_psf_ctl_stract(nitem, psf_ctls)
!
      end subroutine alloc_psf_ctl_stract_c
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_psf_ctl_stract_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(section_controls), pointer :: psf_ctls
!
      call c_f_pointer(blk_ptr, psf_ctls)
      call dealloc_psf_ctl_stract(psf_ctls)
!
      end subroutine dealloc_psf_ctl_stract_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_one_psf_ctl_c(idx, hd_block, blk_ptr)
!
      use ctl_data_section_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(section_controls), pointer :: psf_ctls
!
      call c_f_pointer(blk_ptr, psf_ctls)
      call init_psf_ctl_stract(hd_block,                                &
     &                         psf_ctls%psf_ctl_struct(idx))
      psf_ctls%fname_psf_ctl(idx) = 'NO_FILE'
!
      end subroutine init_one_psf_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine dup_ctls_4_psf_c(ist_org, ist_new, nitem,              &
     &                            org_ptr, new_ptr)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(c_ptr) :: org_ptr, new_ptr
      type(section_controls), pointer :: org_psf_ctls
      type(section_controls), pointer :: new_psf_ctls
!
      call c_f_pointer(org_ptr, org_psf_ctls)
      call c_f_pointer(new_ptr, new_psf_ctls)
      call dup_psf_ctls_list(ist_org, ist_new, nitem,                   &
     &                       org_psf_ctls, new_psf_ctls)
!
      end subroutine dup_ctls_4_psf_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_array_sections_IO_wrap
