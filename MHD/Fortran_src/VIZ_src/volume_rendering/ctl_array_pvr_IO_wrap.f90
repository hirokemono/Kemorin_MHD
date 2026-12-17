!>@file   ctl_array_pvr_IO_wrap.f90
!!@brief  module ctl_array_pvr_IO_wrap
!!
!!@date  Programmed by H.Matsui in Dec. 2026
!
!>@brief control array IO for volume renderings
!!
!!@verbatim
!!      subroutine sel_read_pvr_ctl_array(id_control, hd_block,         &
!!     &                                  pvr_ctls, c_buf)
!!      subroutine sel_write_pvr_ctl_array(id_control, hd_block,        &
!!     &                                   pvr_ctls, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len = kchara), intent(in) :: hd_block
!!        type(volume_rendering_controls),                              &
!!     &               intent(inout), target  :: pvr_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine append_pvr_ctl_struct(idx_in, hd_block, pvr_ctls)
!!      subroutine delete_pvr_ctl_struct(idx_in, pvr_ctls)
!!        integer(kind = kint), intent(in) :: idx_in
!!        character(len=kchara), intent(in) :: hd_block
!!        type(volume_rendering_controls),                              &
!!     &               intent(in), target  :: pvr_ctls
!!@endverbatim
      module ctl_array_pvr_IO_wrap
!
      use iso_c_binding
      use m_precision
!
      use m_machine_parameter
      use t_control_data_pvrs
!
      implicit  none
!
      private :: sel_read_each_pvr_ctl_c
      private :: sel_write_each_pvr_ctl_c
      private :: append_pvr_ctl_struct_c
      private :: num_pvr_controls_c
      private :: check_pvr_controls_c
      private :: alloc_pvr_ctl_struct_c
      private :: dealloc_pvr_ctl_struct_c
      private :: init_one_pvr_ctl_label_c
      private :: dup_pvr_controls_list_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine sel_read_pvr_ctl_array(id_control, hd_block,           &
     &                                  pvr_ctls, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
!
      type(volume_rendering_controls),                                  &
     &                   intent(inout), target :: pvr_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer :: i, j, n
!
!
      call sel_read_control_block_array(id_control, hd_block,           &
     &                                   c_loc(pvr_ctls), c_buf,        &
     &                                   check_pvr_controls_c,          &
     &                                   num_pvr_controls_c,            &
     &                                   alloc_pvr_ctl_struct_c,        &
     &                                   append_pvr_ctl_struct_c,       &
     &                                   sel_read_each_pvr_ctl_c)
!
      do i = 1, pvr_ctls%num_pvr_ctl
        n = pvr_ctls%pvr_ctl_type(i)%pvr_scts_c%num_pvr_sect_ctl
        do j = 1, n
            write(*,*) 'sel_read_ctl_block_each_pvr ', i, j, &
     &    trim(pvr_ctls%pvr_ctl_type(i)%pvr_scts_c%fname_pvr_sect(j))
      end do
      end do
!
      end subroutine sel_read_pvr_ctl_array
!
! -----------------------------------------------------------------------
!
      subroutine sel_write_pvr_ctl_array(id_control, hd_block,          &
     &                                   pvr_ctls, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
      type(volume_rendering_controls), intent(in), target :: pvr_ctls
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_write_control_block_array(id_control, hd_block,          &
     &                                   c_loc(pvr_ctls), c_buf,        &
     &                                   check_pvr_controls_c,          &
     &                                   num_pvr_controls_c,            &
     &                                   sel_write_each_pvr_ctl_c)
!
      end subroutine sel_write_pvr_ctl_array
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_pvr_ctl_struct(idx_in, hd_block, pvr_ctls)
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(volume_rendering_controls),                                  &
     &            intent(inout), target :: pvr_ctls
!
!
      call append_pvr_ctl_struct_c(idx_in, hd_block, c_loc(pvr_ctls))
!
      end subroutine append_pvr_ctl_struct
!
! -----------------------------------------------------------------------
!
      subroutine delete_pvr_ctl_struct(idx_in, pvr_ctls)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      type(volume_rendering_controls),                                  &
     &                   intent(inout), target :: pvr_ctls
!
      type(volume_rendering_controls), target :: tmp_psfs
!
      call delete_control_item_in_array(idx_in, c_loc(pvr_ctls),        &
     &                                  c_loc(tmp_psfs),                &
     &                                  num_pvr_controls_c,             &
     &                                  alloc_pvr_ctl_struct_c,         &
     &                                  dealloc_pvr_ctl_struct_c,       &
     &                                  dup_pvr_controls_list_c)
!
      end subroutine delete_pvr_ctl_struct
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine sel_read_each_pvr_ctl_c(idx, id_ctl, hd_block,         &
     &                                   blk_ptr, c_buf)
!
      use ctl_data_each_pvr_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(volume_rendering_controls), pointer :: pvr_ctls
      integer(kind = kint) :: icount
!
      icount = idx
      if(icount .le. 0) icount = 1
      call c_f_pointer(blk_ptr, pvr_ctls)
      call sel_read_ctl_block_each_pvr(idx, id_ctl, hd_block,           &
     &                                 pvr_ctls%fname_pvr_ctl(icount),  &
     &                                 pvr_ctls%pvr_ctl_type(icount),   &
     &                                 c_buf)
!
      end subroutine sel_read_each_pvr_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_each_pvr_ctl_c(idx, id_ctl, hd_block,        &
     &                                    blk_ptr, c_buf)
!
      use ctl_data_each_pvr_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(volume_rendering_controls), pointer :: pvr_ctls
      integer(kind = kint) :: icount
!
      icount = idx
      if(icount .le. 0) icount = 1
      call c_f_pointer(blk_ptr, pvr_ctls)
      call sel_write_ctl_block_each_pvr(idx, id_ctl, hd_block,          &
     &                                  pvr_ctls%fname_pvr_ctl(icount), &
     &                                  pvr_ctls%pvr_ctl_type(icount),  &
     &                                  c_buf)
!
      end subroutine sel_write_each_pvr_ctl_c
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_pvr_ctl_struct_c(idx_in, hd_block, blk_ptr)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(volume_rendering_controls), target :: tmp_psfs
!
      call append_control_item_in_array(idx_in, hd_block,               &
     &                                  blk_ptr, c_loc(tmp_psfs),       &
     &                                  num_pvr_controls_c,             &
     &                                  alloc_pvr_ctl_struct_c,         &
     &                                  dealloc_pvr_ctl_struct_c,       &
     &                                  init_one_pvr_ctl_label_c,       &
     &                                  dup_pvr_controls_list_c)
!
      end subroutine append_pvr_ctl_struct_c
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      function num_pvr_controls_c(blk_ptr)
!
      integer(kind = kint) :: num_pvr_controls_c
      type(c_ptr) :: blk_ptr
      type(volume_rendering_controls), pointer :: pvr_ctls
!
      call c_f_pointer(blk_ptr, pvr_ctls)
      num_pvr_controls_c = pvr_ctls%num_pvr_ctl
!
      end function num_pvr_controls_c
!
!  ---------------------------------------------------------------------
!
      logical function check_pvr_controls_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
!
      type(volume_rendering_controls), pointer :: pvr_ctls
!
      call c_f_pointer(blk_ptr, pvr_ctls)
      check_pvr_controls_c = allocated(pvr_ctls%pvr_ctl_type)
!
      end function check_pvr_controls_c
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_pvr_ctl_struct_c(nitem, blk_ptr)
!
      integer(kind = kint), intent(in) :: nitem
      type(c_ptr) :: blk_ptr
!
      type(volume_rendering_controls), pointer :: pvr_ctls
!
      call c_f_pointer(blk_ptr, pvr_ctls)
      call alloc_pvr_ctl_struct(nitem, pvr_ctls)
!
      end subroutine alloc_pvr_ctl_struct_c
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_pvr_ctl_struct_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(volume_rendering_controls), pointer :: pvr_ctls
!
      call c_f_pointer(blk_ptr, pvr_ctls)
      call dealloc_pvr_ctl_struct(pvr_ctls)
!
      end subroutine dealloc_pvr_ctl_struct_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_one_pvr_ctl_label_c(idx, hd_block, blk_ptr)
!
      use ctl_data_each_pvr_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(volume_rendering_controls), pointer :: pvr_ctls
!
!
      call c_f_pointer(blk_ptr, pvr_ctls)
      call init_pvr_ctl_label(hd_block, pvr_ctls%pvr_ctl_type(idx))
      pvr_ctls%fname_pvr_ctl(idx) = 'NO_FILE'
!
      end subroutine init_one_pvr_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      subroutine dup_pvr_controls_list_c(ist_org, ist_new, nitem,       &
     &                                   org_ptr, new_ptr)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(c_ptr) :: org_ptr, new_ptr
!
      type(volume_rendering_controls), pointer :: org_pvrs_c
      type(volume_rendering_controls), pointer :: new_pvrs_c
!
      call c_f_pointer(org_ptr, org_pvrs_c)
      call c_f_pointer(new_ptr, new_pvrs_c)
      call dup_pvr_controls_list(ist_org, ist_new, nitem,               &
     &                           org_pvrs_c, new_pvrs_c)
!
      end subroutine dup_pvr_controls_list_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_array_pvr_IO_wrap
