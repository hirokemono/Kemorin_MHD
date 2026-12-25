!>@file   ctl_array_masking_IO.f90
!!@brief  module ctl_array_masking_IO
!!
!!@date  Programmed by H.Matsui in Dec. 2026
!
!>@brief control array IO for volume spectr
!!
!!@verbatim
!!      subroutine sel_read_masking_ctl_array(hd_block,                 &
!!     &                                      mul_mask_c, c_buf)
!!      subroutine sel_write_masking_ctl_array(hd_block,                &
!!     &                                       mul_mask_c, c_buf)
!!        character(len = kchara), intent(in) :: hd_block
!!        type(multi_masking_ctl), intent(inout), target :: mul_mask_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine append_mul_masking_ctl(idx_in, hd_block, mul_mask_c)
!!      subroutine delete_mul_masking_ctl(idx_in, mul_mask_c)
!!        integer(kind = kint), intent(in) :: idx_in
!!        character(len=kchara), intent(in) :: hd_block
!!        type(multi_masking_ctl), intent(inout), target :: mul_mask_c
!!@endverbatim
      module ctl_array_masking_IO
!
      use iso_c_binding
      use m_precision
!
      use m_machine_parameter
      use t_control_data_maskings
!
      implicit  none
!
      private :: sel_read_ctl_block_masking_c
      private :: sel_write_ctl_block_masking_c
      private :: append_mul_masking_ctl_c
      private :: num_masking_ctls_c
      private :: check_masking_ctls_c
      private :: alloc_mul_masking_ctl_c
      private :: dealloc_mul_masking_ctl_c
      private :: init_masking_ctl_label_c
      private :: dup_mul_masking_ctl_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine sel_read_masking_ctl_array(hd_block,                   &
     &                                      mul_mask_c, c_buf)
!
      use select_control_array_IO
!
      character(len = kchara), intent(in) :: hd_block
!
      type(multi_masking_ctl), intent(inout), target :: mul_mask_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_control_block_array(hd_block,                       &
     &                                  c_loc(mul_mask_c), c_buf,       &
     &                                  check_masking_ctls_c,           &
     &                                  num_masking_ctls_c,             &
     &                                  alloc_mul_masking_ctl_c,        &
     &                                  append_mul_masking_ctl_c,       &
     &                                  sel_read_ctl_block_masking_c)
!
      end subroutine sel_read_masking_ctl_array
!
! -----------------------------------------------------------------------
!
      subroutine sel_write_masking_ctl_array(hd_block,                  &
     &                                       mul_mask_c, c_buf)
!
      use select_control_array_IO
!
      character(len = kchara), intent(in) :: hd_block
      type(multi_masking_ctl), intent(in), target :: mul_mask_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_write_control_block_array(hd_block,                      &
     &                                   c_loc(mul_mask_c), c_buf,      &
     &                                   check_masking_ctls_c,          &
     &                                   num_masking_ctls_c,            &
     &                                   sel_write_ctl_block_masking_c)
!
      end subroutine sel_write_masking_ctl_array
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_mul_masking_ctl(idx_in, hd_block, mul_mask_c)
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(multi_masking_ctl), intent(inout), target :: mul_mask_c
!
      call append_mul_masking_ctl_c(idx_in, hd_block,                   &
     &                              c_loc(mul_mask_c))
!
      end subroutine append_mul_masking_ctl
!
! -----------------------------------------------------------------------
!
      subroutine delete_mul_masking_ctl(idx_in, mul_mask_c)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      type(multi_masking_ctl), intent(inout), target :: mul_mask_c
!
      type(multi_masking_ctl), target :: tmp_psfs
!
      call delete_control_item_in_array(idx_in, c_loc(mul_mask_c),      &
     &                                  c_loc(tmp_psfs),                &
     &                                  num_masking_ctls_c,             &
     &                                  alloc_mul_masking_ctl_c,        &
     &                                  dealloc_mul_masking_ctl_c,      &
     &                                  dup_mul_masking_ctl_c)
!
      end subroutine delete_mul_masking_ctl
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine sel_read_ctl_block_masking_c(idx, hd_block,            &
     &                                        blk_ptr, c_buf)
!
      use control_file_masking_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(multi_masking_ctl), pointer :: mul_mask_c
!
      call c_f_pointer(blk_ptr, mul_mask_c)
      call sel_read_ctl_block_masking(idx, hd_block,                    &
     &                                mul_mask_c%fname_mask_ctl(idx),   &
     &                                mul_mask_c%mask_ctl(idx), c_buf)
!
      end subroutine sel_read_ctl_block_masking_c
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_block_masking_c(idx, hd_block,           &
     &                                         blk_ptr, c_buf)
!
      use control_file_masking_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(multi_masking_ctl), pointer :: mul_mask_c
!
      call c_f_pointer(blk_ptr, mul_mask_c)
      call sel_write_ctl_block_masking(idx, hd_block,                   &
     &                                 mul_mask_c%fname_mask_ctl(idx),  &
     &                                 mul_mask_c%mask_ctl(idx), c_buf)
!
      end subroutine sel_write_ctl_block_masking_c
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_mul_masking_ctl_c(idx_in, hd_block, blk_ptr)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(multi_masking_ctl), target :: tmp_meqs
!
      call append_control_item_in_array(idx_in, hd_block,               &
     &                                  blk_ptr, c_loc(tmp_meqs),       &
     &                                  num_masking_ctls_c,             &
     &                                  alloc_mul_masking_ctl_c,        &
     &                                  dealloc_mul_masking_ctl_c,      &
     &                                  init_masking_ctl_label_c,       &
     &                                  dup_mul_masking_ctl_c)
!
      end subroutine append_mul_masking_ctl_c
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      function num_masking_ctls_c(blk_ptr)
!
      integer(kind = kint) :: num_masking_ctls_c
      type(c_ptr) :: blk_ptr
      type(multi_masking_ctl), pointer :: mul_mask_c
!
      call c_f_pointer(blk_ptr, mul_mask_c)
      num_masking_ctls_c = mul_mask_c%num_masking_ctl
!
      end function num_masking_ctls_c
!
!  ---------------------------------------------------------------------
!
      logical function check_masking_ctls_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
!
      type(multi_masking_ctl), pointer :: mul_mask_c
!
      call c_f_pointer(blk_ptr, mul_mask_c)
      check_masking_ctls_c = allocated(mul_mask_c%mask_ctl)
!
      end function check_masking_ctls_c
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_mul_masking_ctl_c(nitem, blk_ptr)
!
      integer(kind = kint), intent(in) :: nitem
      type(c_ptr) :: blk_ptr
!
      type(multi_masking_ctl), pointer :: mul_mask_c
!
      call c_f_pointer(blk_ptr, mul_mask_c)
      call alloc_mul_masking_ctl(nitem, mul_mask_c)
!
      end subroutine alloc_mul_masking_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_mul_masking_ctl_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(multi_masking_ctl), pointer :: mul_mask_c
!
      call c_f_pointer(blk_ptr, mul_mask_c)
      call dealloc_mul_masking_ctl(mul_mask_c)
!
      end subroutine dealloc_mul_masking_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_masking_ctl_label_c(idx, hd_block, blk_ptr)
!
      use t_control_data_masking
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(multi_masking_ctl), pointer :: mul_mask_c
!
      call c_f_pointer(blk_ptr, mul_mask_c)
      call init_masking_ctl_label(hd_block,                        &
     &                            mul_mask_c%mask_ctl(idx))
      mul_mask_c%fname_mask_ctl(idx) = 'NO_FILE'
!
      end subroutine init_masking_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      subroutine dup_mul_masking_ctl_c(ist_org, ist_new, nitem,         &
     &                                 org_ptr, new_ptr)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(c_ptr) :: org_ptr, new_ptr
      type(multi_masking_ctl), pointer :: org_mul_mask_c
      type(multi_masking_ctl), pointer :: new_mul_mask_c
!
      call c_f_pointer(org_ptr, org_mul_mask_c)
      call c_f_pointer(new_ptr, new_mul_mask_c)
      call dup_mul_masking_ctl(ist_org, ist_new, nitem,                 &
     &                         org_mul_mask_c, new_mul_mask_c)
!
      end subroutine dup_mul_masking_ctl_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_array_masking_IO
