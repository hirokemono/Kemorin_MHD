!>@file   ctl_array_mid_equator_IO.f90
!!@brief  module ctl_array_mid_equator_IO
!!
!!@date  Programmed by H.Matsui in Dec. 2026
!
!>@brief control array IO for monitor at mid-depth in equator
!!
!!@verbatim
!!      subroutine sel_read_mid_eq_mntr_ctl_array(hd_block,             &
!!     &                                          meq_ctls, c_buf)
!!      subroutine sel_write_mid_eq_mntr_ctl_array(hd_block,            &
!!     &                                           meq_ctls, c_buf)
!!        character(len = kchara), intent(in) :: hd_block
!!        type(mid_equator_controls), intent(inout), target :: meq_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine append_mid_equator_ctl(idx_in, hd_block, meq_ctls)
!!      subroutine delete_mid_equator_ctl(idx_in, meq_ctls)
!!        integer(kind = kint), intent(in) :: idx_in
!!        character(len=kchara), intent(in) :: hd_block
!!        type(mid_equator_controls), intent(inout), target :: meq_ctls
!!@endverbatim
      module ctl_array_mid_equator_IO
!
      use iso_c_binding
      use m_precision
!
      use m_machine_parameter
      use t_ctl_data_circles
!
      implicit  none
!
      private :: sel_read_ctl_file_mid_eq_c
      private :: sel_write_ctl_file_mid_eq_c
      private :: append_mid_equator_ctl_c
      private :: num_mid_equator_ctls_c
      private :: check_mid_equator_ctls_c
      private :: alloc_mid_equator_controls_c
      private :: dealloc_mid_equator_controls_c
      private :: init_mid_eq_mntr_ctl_label_c
      private :: dup_mid_equator_ctls_list_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine sel_read_mid_eq_mntr_ctl_array(hd_block,               &
     &                                          meq_ctls, c_buf)
!
      use select_control_array_IO
!
      character(len = kchara), intent(in) :: hd_block
!
      type(mid_equator_controls), intent(inout), target :: meq_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_control_block_array                                 &
     &                               (hd_block, c_loc(meq_ctls), c_buf, &
     &                                check_mid_equator_ctls_c,         &
     &                                num_mid_equator_ctls_c,           &
     &                                alloc_mid_equator_controls_c,     &
     &                                append_mid_equator_ctl_c,         &
     &                                sel_read_ctl_file_mid_eq_c)
!
      end subroutine sel_read_mid_eq_mntr_ctl_array
!
! -----------------------------------------------------------------------
!
      subroutine sel_write_mid_eq_mntr_ctl_array(hd_block,              &
     &                                           meq_ctls, c_buf)
!
      use select_control_array_IO
!
      character(len = kchara), intent(in) :: hd_block
      type(mid_equator_controls), intent(in), target :: meq_ctls
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_write_control_block_array                                &
     &                               (hd_block, c_loc(meq_ctls), c_buf, &
     &                                check_mid_equator_ctls_c,         &
     &                                num_mid_equator_ctls_c,           &
     &                                sel_write_ctl_file_mid_eq_c)
!
      end subroutine sel_write_mid_eq_mntr_ctl_array
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_mid_equator_ctl(idx_in, hd_block, meq_ctls)
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(mid_equator_controls), intent(inout), target :: meq_ctls
!
      call append_mid_equator_ctl_c(idx_in, hd_block, c_loc(meq_ctls))
!
      end subroutine append_mid_equator_ctl
!
! -----------------------------------------------------------------------
!
      subroutine delete_mid_equator_ctl(idx_in, meq_ctls)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      type(mid_equator_controls), intent(inout), target :: meq_ctls
!
      type(mid_equator_controls), target :: tmp_psfs
!
      call delete_control_item_in_array(idx_in, c_loc(meq_ctls),        &
     &                                  c_loc(tmp_psfs),                &
     &                                  num_mid_equator_ctls_c,         &
     &                                  alloc_mid_equator_controls_c,   &
     &                                  dealloc_mid_equator_controls_c, &
     &                                  dup_mid_equator_ctls_list_c)
!
      end subroutine delete_mid_equator_ctl
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine sel_read_ctl_file_mid_eq_c(idx, hd_block,              &
     &                                      blk_ptr, c_buf)
!
      use ctl_file_mid_equator_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(mid_equator_controls), pointer :: meq_ctls
!
      call c_f_pointer(blk_ptr, meq_ctls)
      call sel_read_ctl_file_mid_equator(idx, hd_block,                 &
     &                                   meq_ctls%fname_meq_ctl(idx),   &
     &                                   meq_ctls%meq_ctl(idx), c_buf)
!
      end subroutine sel_read_ctl_file_mid_eq_c
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_file_mid_eq_c(idx, hd_block,             &
     &                                       blk_ptr, c_buf)
!
      use ctl_file_mid_equator_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(mid_equator_controls), pointer :: meq_ctls
!
      call c_f_pointer(blk_ptr, meq_ctls)
      call sel_write_ctl_file_mid_equator(idx, hd_block,                &
     &                                   meq_ctls%fname_meq_ctl(idx),   &
     &                                   meq_ctls%meq_ctl(idx), c_buf)
!
      end subroutine sel_write_ctl_file_mid_eq_c
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_mid_equator_ctl_c(idx_in, hd_block, blk_ptr)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(mid_equator_controls), target :: tmp_meqs
!
      call append_control_item_in_array(idx_in, hd_block,               &
     &                                  blk_ptr, c_loc(tmp_meqs),       &
     &                                  num_mid_equator_ctls_c,         &
     &                                  alloc_mid_equator_controls_c,   &
     &                                  dealloc_mid_equator_controls_c, &
     &                                  init_mid_eq_mntr_ctl_label_c,   &
     &                                  dup_mid_equator_ctls_list_c)
!
      end subroutine append_mid_equator_ctl_c
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      function num_mid_equator_ctls_c(blk_ptr)
!
      integer(kind = kint) :: num_mid_equator_ctls_c
      type(c_ptr) :: blk_ptr
      type(mid_equator_controls), pointer :: meq_ctls
!
      call c_f_pointer(blk_ptr, meq_ctls)
      num_mid_equator_ctls_c = meq_ctls%num_meq_ctl
!
      end function num_mid_equator_ctls_c
!
!  ---------------------------------------------------------------------
!
      logical function check_mid_equator_ctls_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
!
      type(mid_equator_controls), pointer :: meq_ctls
!
      call c_f_pointer(blk_ptr, meq_ctls)
      check_mid_equator_ctls_c = allocated(meq_ctls%meq_ctl)
!
      end function check_mid_equator_ctls_c
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_mid_equator_controls_c(nitem, blk_ptr)
!
      integer(kind = kint), intent(in) :: nitem
      type(c_ptr) :: blk_ptr
!
      type(mid_equator_controls), pointer :: meq_ctls
!
      call c_f_pointer(blk_ptr, meq_ctls)
      call alloc_mid_equator_controls(nitem, meq_ctls)
!
      end subroutine alloc_mid_equator_controls_c
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_mid_equator_controls_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(mid_equator_controls), pointer :: meq_ctls
!
      call c_f_pointer(blk_ptr, meq_ctls)
      call dealloc_mid_equator_controls(meq_ctls)
!
      end subroutine dealloc_mid_equator_controls_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_mid_eq_mntr_ctl_label_c(idx, hd_block, blk_ptr)
!
      use ctl_data_isosurface_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(mid_equator_controls), pointer :: meq_ctls
!
      call c_f_pointer(blk_ptr, meq_ctls)
      call init_mid_eq_monitor_ctl_label(hd_block,                      &
     &                                   meq_ctls%meq_ctl(idx))
      meq_ctls%fname_meq_ctl(idx) = 'NO_FILE'
!
      end subroutine init_mid_eq_mntr_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      subroutine dup_mid_equator_ctls_list_c(ist_org, ist_new, nitem,   &
     &                                       org_ptr, new_ptr)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(c_ptr) :: org_ptr, new_ptr
      type(mid_equator_controls), pointer :: org_meq_ctls
      type(mid_equator_controls), pointer :: new_meq_ctls
!
      call c_f_pointer(org_ptr, org_meq_ctls)
      call c_f_pointer(new_ptr, new_meq_ctls)
      call dup_mid_equator_ctls_list(ist_org, ist_new, nitem,           &
     &                               org_meq_ctls, new_meq_ctls)
!
      end subroutine dup_mid_equator_ctls_list_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_array_mid_equator_IO
