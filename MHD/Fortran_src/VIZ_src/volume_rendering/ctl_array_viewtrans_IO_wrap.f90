!>@file   ctl_array_viewtrans_IO_wrap.f90
!!@brief  module ctl_array_viewtrans_IO_wrap
!!
!!@date  Programmed by H.Matsui in Dec. 2026
!
!>@brief control array IO for cross sections
!!
!!@verbatim
!!      subroutine sel_read_view_trans_ctl_array(id_control, hd_block,  &
!!     &                                         mul_mats_c, c_buf)
!!      subroutine sel_write_view_trans_ctl_array(id_control, hd_block, &
!!     &                                          mul_mats_c, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len = kchara), intent(in) :: hd_block
!!        type(multi_modelview_ctl), intent(inout), target:: mul_mats_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine append_mul_view_trans_ctl(idx_in, hd_block,          &
!!                                           mul_mats_c)
!!      subroutine delete_mul_view_trans_ctl(idx_in, mul_mats_c)
!!        integer(kind = kint), intent(in) :: idx_in
!!        character(len=kchara), intent(in) :: hd_block
!!        type(multi_modelview_ctl), intent(inout),target :: mul_mats_c
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!    array map_rendering_ctl
!!      file   map_rendering_ctl   'ctl_map_cmb'
!!    end array map_rendering_ctl
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
      module ctl_array_viewtrans_IO_wrap
!
      use iso_c_binding
      use m_precision
!
      use m_machine_parameter
      use t_ctl_data_view_transfers
!
      implicit  none
!
      private :: sel_read_each_viewtrans_ctl_c
      private :: sel_write_each_viewtrans_ctl_c
      private :: append_view_transfer_control_c
      private :: num_view_transfer_ctl_c
      private :: check_viewtrans_ctl_stract_c
      private :: alloc_viewtrans_ctl_stract_c
      private :: dealloc_viewtrans_ctl_stract_c
      private :: init_one_view_transfer_ctl_c
      private :: dup_view_transfer_ctls_list_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine sel_read_view_trans_ctl_array(id_control, hd_block,    &
     &                                         mul_mats_c, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
!
      type(multi_modelview_ctl), intent(inout), target :: mul_mats_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_control_block_array(id_control, hd_block,           &
     &                                  c_loc(mul_mats_c), c_buf,       &
     &                                  check_viewtrans_ctl_stract_c,   &
     &                                  num_view_transfer_ctl_c,        &
     &                                  alloc_viewtrans_ctl_stract_c,   &
     &                                  append_view_transfer_control_c, &
     &                                  sel_read_each_viewtrans_ctl_c)
!
      end subroutine sel_read_view_trans_ctl_array
!
! -----------------------------------------------------------------------
!
      subroutine sel_write_view_trans_ctl_array(id_control, hd_block,   &
     &                                          mul_mats_c, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
      type(multi_modelview_ctl), intent(in), target :: mul_mats_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_write_control_block_array(id_control, hd_block,          &
     &                                  c_loc(mul_mats_c), c_buf,       &
     &                                  check_viewtrans_ctl_stract_c,   &
     &                                  num_view_transfer_ctl_c,        &
     &                                  sel_write_each_viewtrans_ctl_c)
!
      end subroutine sel_write_view_trans_ctl_array
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_mul_view_trans_ctl(idx_in,                      &
     &                                     hd_block, mul_mats_c)
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(multi_modelview_ctl), intent(inout), target :: mul_mats_c
!
!
      call append_view_transfer_control_c(idx_in, hd_block,             &
     &                                    c_loc(mul_mats_c))
!
      end subroutine append_mul_view_trans_ctl
!
! -----------------------------------------------------------------------
!
      subroutine delete_mul_view_trans_ctl(idx_in, mul_mats_c)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      type(multi_modelview_ctl), intent(inout), target :: mul_mats_c
!
      type(multi_modelview_ctl), target :: tmp_psfs
!
      call delete_control_item_in_array(idx_in, c_loc(mul_mats_c),      &
     &                                  c_loc(tmp_psfs),                &
     &                                  num_view_transfer_ctl_c,        &
     &                                  alloc_viewtrans_ctl_stract_c,   &
     &                                  dealloc_viewtrans_ctl_stract_c, &
     &                                  dup_view_transfer_ctls_list_c)
!
      end subroutine delete_mul_view_trans_ctl
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine sel_read_each_viewtrans_ctl_c(idx, id_ctl, hd_block,   &
     &                                         blk_ptr, c_buf)
!
      use ctl_data_view_trans_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(multi_modelview_ctl), pointer :: mul_mats_c
!
      call c_f_pointer(blk_ptr, mul_mats_c)
      call sel_read_ctl_view_transfer(idx, id_ctl, hd_block,            &
     &                                mul_mats_c%fname_mat_ctl(idx),    &
     &                                mul_mats_c%matrices(idx), c_buf)
!
      end subroutine sel_read_each_viewtrans_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_each_viewtrans_ctl_c(idx, id_ctl, hd_block,  &
     &                                          blk_ptr, c_buf)
!
      use ctl_data_view_trans_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(multi_modelview_ctl), pointer :: mul_mats_c
!
      call c_f_pointer(blk_ptr, mul_mats_c)
      call sel_write_ctl_view_transfer(idx, id_ctl, hd_block,           &
     &                                 mul_mats_c%fname_mat_ctl(idx),   &
     &                                 mul_mats_c%matrices(idx),        &
     &                                 c_buf)
!
      end subroutine sel_write_each_viewtrans_ctl_c
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_view_transfer_control_c(idx_in,                 &
     &                                           hd_block, blk_ptr)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(multi_modelview_ctl), target :: tmp_psfs
!
      call append_control_item_in_array(idx_in, hd_block,               &
     &                                  blk_ptr, c_loc(tmp_psfs),       &
     &                                  num_view_transfer_ctl_c,        &
     &                                  alloc_viewtrans_ctl_stract_c,   &
     &                                  dealloc_viewtrans_ctl_stract_c, &
     &                                  init_one_view_transfer_ctl_c,   &
     &                                  dup_view_transfer_ctls_list_c)
!
      end subroutine append_view_transfer_control_c
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      function num_view_transfer_ctl_c(blk_ptr)
!
      integer(kind = kint) :: num_view_transfer_ctl_c
      type(c_ptr) :: blk_ptr
      type(multi_modelview_ctl), pointer :: mul_mats_c
!
      call c_f_pointer(blk_ptr, mul_mats_c)
      num_view_transfer_ctl_c = mul_mats_c%num_modelviews_c
!
      end function num_view_transfer_ctl_c
!
!  ---------------------------------------------------------------------
!
      logical function check_viewtrans_ctl_stract_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
!
      type(multi_modelview_ctl), pointer :: mul_mats_c
!
      call c_f_pointer(blk_ptr, mul_mats_c)
      check_viewtrans_ctl_stract_c = allocated(mul_mats_c%matrices)
!
      end function check_viewtrans_ctl_stract_c
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_viewtrans_ctl_stract_c(nitem, blk_ptr)
!
      integer(kind = kint), intent(in) :: nitem
      type(c_ptr) :: blk_ptr
!
      type(multi_modelview_ctl), pointer :: mul_mats_c
!
      call c_f_pointer(blk_ptr, mul_mats_c)
      call alloc_multi_modeview_ctl(nitem, mul_mats_c)
!
      end subroutine alloc_viewtrans_ctl_stract_c
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_viewtrans_ctl_stract_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(multi_modelview_ctl), pointer :: mul_mats_c
!
      call c_f_pointer(blk_ptr, mul_mats_c)
      call dealloc_multi_modeview_ctl(mul_mats_c)
!
      end subroutine dealloc_viewtrans_ctl_stract_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_one_view_transfer_ctl_c(idx, hd_block, blk_ptr)
!
      use ctl_data_view_transfer_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(multi_modelview_ctl), pointer :: mul_mats_c
!
      call c_f_pointer(blk_ptr, mul_mats_c)
      call init_view_transfer_ctl_label(hd_block,                       &
     &                                  mul_mats_c%matrices(idx))
      mul_mats_c%fname_mat_ctl(idx) = 'NO_FILE'
!
      end subroutine init_one_view_transfer_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine dup_view_transfer_ctls_list_c(ist_org, ist_new, nitem, &
     &                                         org_ptr, new_ptr)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(c_ptr) :: org_ptr, new_ptr
      type(multi_modelview_ctl), pointer :: org_mul_mats_c
      type(multi_modelview_ctl), pointer :: new_mul_mats_c
!
      call c_f_pointer(org_ptr, org_mul_mats_c)
      call c_f_pointer(new_ptr, new_mul_mats_c)
      call dup_view_trans_ctls_list(ist_org, ist_new, nitem,            &
     &                              org_mul_mats_c, new_mul_mats_c)
!
      end subroutine dup_view_transfer_ctls_list_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_array_viewtrans_IO_wrap
