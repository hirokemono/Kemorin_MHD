!>@file   ctl_array_fline_IO_wrap.f90
!!@brief  module ctl_array_fline_IO_wrap
!!
!!@date  Programmed by H.Matsui in Dec. 2026
!
!>@brief control array IO for volume renderings
!!
!!@verbatim
!!      subroutine sel_read_fieldline_ctl_array(id_control, hd_block,   &
!!     &                                        fline_ctls, c_buf)
!!      subroutine sel_write_fieldline_ctl_array(id_control, hd_block,  &
!!     &                                         fline_ctls, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len = kchara), intent(in) :: hd_block
!!        type(fieldline_controls), intent(inout), target :: fline_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine append_fline_control(idx_in, hd_block, fline_ctls)
!!      subroutine delete_fline_control(idx_in, fline_ctls)
!!        integer(kind = kint), intent(in) :: idx_in
!!        character(len=kchara), intent(in) :: hd_block
!!        type(fieldline_controls), intent(in), target  :: fline_ctls
!!@endverbatim
      module ctl_array_fline_IO_wrap
!
      use iso_c_binding
      use m_precision
!
      use m_machine_parameter
      use t_control_data_flines
!
      implicit  none
!
      private :: sel_read_each_fline_ctl_c
      private :: sel_write_each_fline_ctl_c
      private :: append_fline_control_c
      private :: num_fline_controls_c
      private :: check_fline_controls_c
      private :: alloc_fline_ctl_struct_c
      private :: dealloc_fline_ctl_struct_c
      private :: init_one_fline_ctl_label_c
      private :: dup_fline_controls_list_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine sel_read_fieldline_ctl_array(id_control, hd_block,     &
     &                                        fline_ctls, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
!
      type(fieldline_controls), intent(inout), target :: fline_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_control_block_array(id_control, hd_block,           &
     &                                   c_loc(fline_ctls), c_buf,      &
     &                                   check_fline_controls_c,        &
     &                                   num_fline_controls_c,          &
     &                                   alloc_fline_ctl_struct_c,      &
     &                                   append_fline_control_c,        &
     &                                   sel_read_each_fline_ctl_c)
!
      end subroutine sel_read_fieldline_ctl_array
!
! -----------------------------------------------------------------------
!
      subroutine sel_write_fieldline_ctl_array(id_control, hd_block,    &
     &                                         fline_ctls, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
      type(fieldline_controls), intent(in), target :: fline_ctls
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_write_control_block_array(id_control, hd_block,          &
     &                                   c_loc(fline_ctls), c_buf,      &
     &                                   check_fline_controls_c,        &
     &                                   num_fline_controls_c,          &
     &                                   sel_write_each_fline_ctl_c)
!
      end subroutine sel_write_fieldline_ctl_array
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_fline_control(idx_in, hd_block, fline_ctls)
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(fieldline_controls), intent(inout), target :: fline_ctls
!
!
      call append_fline_control_c(idx_in, hd_block, c_loc(fline_ctls))
!
      end subroutine append_fline_control
!
! -----------------------------------------------------------------------
!
      subroutine delete_fline_control(idx_in, fline_ctls)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      type(fieldline_controls), intent(inout), target :: fline_ctls
!
      type(fieldline_controls), target :: tmp_psfs
!
      call delete_control_item_in_array(idx_in, c_loc(fline_ctls),      &
     &                                  c_loc(tmp_psfs),                &
     &                                  num_fline_controls_c,           &
     &                                  alloc_fline_ctl_struct_c,       &
     &                                  dealloc_fline_ctl_struct_c,     &
     &                                  dup_fline_controls_list_c)
!
      end subroutine delete_fline_control
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine sel_read_each_fline_ctl_c(idx, id_ctl, hd_block,       &
     &                                     blk_ptr, c_buf)
!
      use ctl_data_fieldlines_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(fieldline_controls), pointer :: fline_ctls
      integer(kind = kint) :: icount
!
      icount = idx
      if(icount .le. 0) icount = 1
      call c_f_pointer(blk_ptr, fline_ctls)
      call sel_read_ctl_fieldline(idx, id_ctl, hd_block,                &
     &                           fline_ctls%fname_fline_ctl(icount),    &
     &                           fline_ctls%fline_ctl_struct(icount),   &
     &                           c_buf)
!
      end subroutine sel_read_each_fline_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_each_fline_ctl_c(idx, id_ctl, hd_block,      &
     &                                      blk_ptr, c_buf)
!
      use ctl_data_fieldlines_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(fieldline_controls), pointer :: fline_ctls
      integer(kind = kint) :: icount
!
      icount = idx
      if(icount .le. 0) icount = 1
      call c_f_pointer(blk_ptr, fline_ctls)
      call sel_write_ctl_fieldline(idx, id_ctl, hd_block,               &
     &                             fline_ctls%fname_fline_ctl(icount),  &
     &                             fline_ctls%fline_ctl_struct(icount), &
     &                             c_buf)
!
      end subroutine sel_write_each_fline_ctl_c
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_fline_control_c(idx_in, hd_block, blk_ptr)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(fieldline_controls), target :: tmp_psfs
!
      call append_control_item_in_array(idx_in, hd_block,               &
     &                                  blk_ptr, c_loc(tmp_psfs),       &
     &                                  num_fline_controls_c,           &
     &                                  alloc_fline_ctl_struct_c,       &
     &                                  dealloc_fline_ctl_struct_c,     &
     &                                  init_one_fline_ctl_label_c,     &
     &                                  dup_fline_controls_list_c)
!
      end subroutine append_fline_control_c
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      function num_fline_controls_c(blk_ptr)
!
      integer(kind = kint) :: num_fline_controls_c
      type(c_ptr) :: blk_ptr
      type(fieldline_controls), pointer :: fline_ctls
!
      call c_f_pointer(blk_ptr, fline_ctls)
      num_fline_controls_c = fline_ctls%num_fline_ctl
!
      end function num_fline_controls_c
!
!  ---------------------------------------------------------------------
!
      logical function check_fline_controls_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
!
      type(fieldline_controls), pointer :: fline_ctls
!
      call c_f_pointer(blk_ptr, fline_ctls)
      check_fline_controls_c = allocated(fline_ctls%fline_ctl_struct)
!
      end function check_fline_controls_c
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_fline_ctl_struct_c(nitem, blk_ptr)
!
      integer(kind = kint), intent(in) :: nitem
      type(c_ptr) :: blk_ptr
!
      type(fieldline_controls), pointer :: fline_ctls
!
      call c_f_pointer(blk_ptr, fline_ctls)
      call alloc_fline_ctl_struct(nitem, fline_ctls)
!
      end subroutine alloc_fline_ctl_struct_c
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_fline_ctl_struct_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(fieldline_controls), pointer :: fline_ctls
!
      call c_f_pointer(blk_ptr, fline_ctls)
      call dealloc_fline_ctl_struct(fline_ctls)
!
      end subroutine dealloc_fline_ctl_struct_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_one_fline_ctl_label_c(idx, hd_block, blk_ptr)
!
      use ctl_data_field_line_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(fieldline_controls), pointer :: fline_ctls
!
!
      call c_f_pointer(blk_ptr, fline_ctls)
      call init_field_line_ctl_label(hd_block,                          &
     &                               fline_ctls%fline_ctl_struct(idx))
      fline_ctls%fname_fline_ctl(idx) = 'NO_FILE'
!
      end subroutine init_one_fline_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      subroutine dup_fline_controls_list_c(ist_org, ist_new, nitem,     &
     &                                   org_ptr, new_ptr)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(c_ptr) :: org_ptr, new_ptr
!
      type(fieldline_controls), pointer :: org_flines_c
      type(fieldline_controls), pointer :: new_flines_c
!
      call c_f_pointer(org_ptr, org_flines_c)
      call c_f_pointer(new_ptr, new_flines_c)
      call dup_fline_controls_list(ist_org, ist_new, nitem,             &
     &                             org_flines_c, new_flines_c)
!
      end subroutine dup_fline_controls_list_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_array_fline_IO_wrap
