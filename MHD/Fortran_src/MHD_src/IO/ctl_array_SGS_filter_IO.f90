!>@file   ctl_array_SGS_filter_IO.f90
!!@brief  module ctl_array_SGS_filter_IO
!!
!!@date  Programmed by H.Matsui in Dec. 2026
!
!>@brief control array IO for SGS filters
!!
!!@verbatim
!!      subroutine sel_read_ctl_array_SGS_filter(hd_block,              &
!!     &                                         sph_fil_ctls, c_buf)
!!      subroutine sel_write_ctl_array_SGS_filter(hd_block,             &
!!     &                                          sph_fil_ctls, c_buf)
!!        character(len = kchara), intent(in) :: hd_block
!!        type(sph_filter_controls), intent(inout), target              &
!!     &                                      :: sph_fil_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine append_sgs_filter_control(idx_in, hd_block,          &
!!     &                                     sph_fil_ctls)
!!      subroutine delete_sgs_filter_control(idx_in, sph_fil_ctls)
!!        integer(kind = kint), intent(in) :: idx_in
!!        character(len=kchara), intent(in) :: hd_block
!!        type(sph_filter_controls), intent(inout), target              &
!!     &                                      :: sph_fil_ctls
!!@endverbatim
      module ctl_array_SGS_filter_IO
!
      use iso_c_binding
      use m_precision
!
      use m_machine_parameter
      use t_ctl_array_SGS_filter
!
      implicit  none
!
      private :: sel_read_ctl_block_SGS_fil_c
      private :: sel_write_ctl_block_SGS_fil_c
      private :: append_sgs_filter_control_c
      private :: num_sgs_filter_ctls_c
      private :: check_sgs_filter_ctls_c
      private :: alloc_sgs_filter_ctls_c
      private :: dealloc_sgs_filter_ctls_c
      private :: init_one_SGS_filter_ctl_c
      private :: dup_sgs_filter_ctl_stract_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine sel_read_ctl_array_SGS_filter(hd_block,                &
     &                                         sph_fil_ctls, c_buf)
!
      use select_control_array_IO
!
      character(len = kchara), intent(in) :: hd_block
!
      type(sph_filter_controls), intent(inout), target :: sph_fil_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_control_block_array(hd_block,                       &
     &                                  c_loc(sph_fil_ctls), c_buf,     &
     &                                  check_sgs_filter_ctls_c,        &
     &                                  num_sgs_filter_ctls_c,          &
     &                                  alloc_sgs_filter_ctls_c,        &
     &                                  append_sgs_filter_control_c,    &
     &                                  sel_read_ctl_block_SGS_fil_c)
!
      end subroutine sel_read_ctl_array_SGS_filter
!
! -----------------------------------------------------------------------
!
      subroutine sel_write_ctl_array_SGS_filter(hd_block,               &
     &                                          sph_fil_ctls, c_buf)
!
      use select_control_array_IO
!
      character(len = kchara), intent(in) :: hd_block
      type(sph_filter_controls), intent(in), target :: sph_fil_ctls
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_write_control_block_array(hd_block,                      &
     &                                   c_loc(sph_fil_ctls), c_buf,    &
     &                                   check_sgs_filter_ctls_c,       &
     &                                   num_sgs_filter_ctls_c,         &
     &                                   sel_write_ctl_block_SGS_fil_c)
!
      end subroutine sel_write_ctl_array_SGS_filter
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_sgs_filter_control(idx_in, hd_block,            &
     &                                     sph_fil_ctls)
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(sph_filter_controls), intent(inout), target :: sph_fil_ctls
!
!
      call append_sgs_filter_control_c(idx_in, hd_block,                &
     &                                 c_loc(sph_fil_ctls))
!
      end subroutine append_sgs_filter_control
!
! -----------------------------------------------------------------------
!
      subroutine delete_sgs_filter_control(idx_in, sph_fil_ctls)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      type(sph_filter_controls), intent(inout), target :: sph_fil_ctls
!
      type(sph_filter_controls), target :: tmp_psfs
!
      call delete_control_item_in_array(idx_in, c_loc(sph_fil_ctls),    &
     &                                  c_loc(tmp_psfs),                &
     &                                  num_sgs_filter_ctls_c,          &
     &                                  alloc_sgs_filter_ctls_c,        &
     &                                  dealloc_sgs_filter_ctls_c,      &
     &                                  dup_sgs_filter_ctl_stract_c)
!
      end subroutine delete_sgs_filter_control
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine sel_read_ctl_block_SGS_fil_c(idx, hd_block,            &
     &                                        blk_ptr, c_buf)
!
      use ctl_file_SGS_filter_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(sph_filter_controls), pointer :: sph_fil_ctls
!
      call c_f_pointer(blk_ptr, sph_fil_ctls)
      call sel_read_ctl_block_SGS_filter(idx, hd_block,                 &
     &                                sph_fil_ctls%fname_sfil_ctl(idx), &
     &                                sph_fil_ctls%sph_filter_ctl(idx), &
     &                                c_buf)
!
      end subroutine sel_read_ctl_block_SGS_fil_c
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_block_SGS_fil_c(idx, hd_block,           &
     &                                         blk_ptr, c_buf)
!
      use ctl_file_SGS_filter_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(sph_filter_controls), pointer :: sph_fil_ctls
!
      call c_f_pointer(blk_ptr, sph_fil_ctls)
      call sel_write_ctl_block_SGS_filter(idx, hd_block,                &
     &                                sph_fil_ctls%fname_sfil_ctl(idx), &
     &                                sph_fil_ctls%sph_filter_ctl(idx), &
     &                                c_buf)
!
      end subroutine sel_write_ctl_block_SGS_fil_c
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_sgs_filter_control_c(idx_in, hd_block, blk_ptr)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(sph_filter_controls), target :: tmp_psfs
!
      call append_control_item_in_array(idx_in, hd_block,               &
     &                                  blk_ptr, c_loc(tmp_psfs),       &
     &                                  num_sgs_filter_ctls_c,          &
     &                                  alloc_sgs_filter_ctls_c,        &
     &                                  dealloc_sgs_filter_ctls_c,      &
     &                                  init_one_SGS_filter_ctl_c,      &
     &                                  dup_sgs_filter_ctl_stract_c)
!
      end subroutine append_sgs_filter_control_c
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      function num_sgs_filter_ctls_c(blk_ptr)
!
      integer(kind = kint) :: num_sgs_filter_ctls_c
      type(c_ptr) :: blk_ptr
      type(sph_filter_controls), pointer :: sph_fil_ctls
!
      call c_f_pointer(blk_ptr, sph_fil_ctls)
      num_sgs_filter_ctls_c = sph_fil_ctls%num_sph_filter_ctl
!
      end function num_sgs_filter_ctls_c
!
!  ---------------------------------------------------------------------
!
      logical function check_sgs_filter_ctls_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
!
      type(sph_filter_controls), pointer :: sph_fil_ctls
!
      call c_f_pointer(blk_ptr, sph_fil_ctls)
      check_sgs_filter_ctls_c = allocated(sph_fil_ctls%sph_filter_ctl)
!
      end function check_sgs_filter_ctls_c
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_sgs_filter_ctls_c(nitem, blk_ptr)
!
      integer(kind = kint), intent(in) :: nitem
      type(c_ptr) :: blk_ptr
!
      type(sph_filter_controls), pointer :: sph_fil_ctls
!
      call c_f_pointer(blk_ptr, sph_fil_ctls)
      call alloc_sgs_filter_ctl_stract(nitem, sph_fil_ctls)
!
      end subroutine alloc_sgs_filter_ctls_c
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_sgs_filter_ctls_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(sph_filter_controls), pointer :: sph_fil_ctls
!
      call c_f_pointer(blk_ptr, sph_fil_ctls)
      call dealloc_sgs_filter_ctl_stract(sph_fil_ctls)
!
      end subroutine dealloc_sgs_filter_ctls_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_one_SGS_filter_ctl_c(idx, hd_block, blk_ptr)
!
      use t_ctl_data_SGS_filter
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(sph_filter_controls), pointer :: sph_fil_ctls
!
      call c_f_pointer(blk_ptr, sph_fil_ctls)
      call init_control_SGS_filter_label(hd_block,                      &
     &                                sph_fil_ctls%sph_filter_ctl(idx))
      sph_fil_ctls%fname_sfil_ctl(idx) = 'NO_FILE'
!
      end subroutine init_one_SGS_filter_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine dup_sgs_filter_ctl_stract_c(ist_org, ist_new, nitem,   &
     &                                       org_ptr, new_ptr)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(c_ptr) :: org_ptr, new_ptr
      type(sph_filter_controls), pointer :: org_sfil_c
      type(sph_filter_controls), pointer :: new_sfil_c
!
      call c_f_pointer(org_ptr, org_sfil_c)
      call c_f_pointer(new_ptr, new_sfil_c)
      call dup_sgs_filter_ctl_stract(ist_org, ist_new, nitem,           &
     &                               org_sfil_c, new_sfil_c)
!
      end subroutine dup_sgs_filter_ctl_stract_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_array_SGS_filter_IO
