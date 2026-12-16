!>@file   ctl_array_maps_IO_wrap.f90
!!@brief  module ctl_array_maps_IO_wrap
!!
!!@date  Programmed by H.Matsui in Dec. 2026
!
!>@brief control array IO for cross sections
!!
!!@verbatim
!!      subroutine sel_read_maps_ctl_array(id_control, hd_block,        &
!!     &                                   map_ctls, c_buf)
!!      subroutine sel_write_maps_ctl_array(id_control, hd_block,       &
!!     &                                    map_ctls, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len = kchara), intent(in) :: hd_block
!!        type(map_rendering_controls), intent(inout), target:: map_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine append_map_render_control(idx_in, hd_block,          &
!!                                           map_ctls)
!!      subroutine delete_map_render_control(idx_in, map_ctls)
!!        integer(kind = kint), intent(in) :: idx_in
!!        character(len=kchara), intent(in) :: hd_block
!!        type(map_rendering_controls), intent(inout),target :: map_ctls
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!    array map_rendering_ctl
!!      file   map_rendering_ctl   'ctl_map_cmb'
!!    end array map_rendering_ctl
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
      module ctl_array_maps_IO_wrap
!
      use iso_c_binding
      use m_precision
!
      use m_machine_parameter
      use t_control_data_maps
!
      implicit  none
!
      private :: sel_read_each_map_ctl_c
      private :: sel_write_each_map_ctl_c
      private :: append_maps_control_c
      private :: num_map_ctl_c
      private :: check_map_ctl_stract_c
      private :: alloc_map_ctl_stract_c
      private :: dealloc_map_ctl_stract_c
      private :: init_one_map_ctl_c
      private :: dup_ctls_4_map_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine sel_read_maps_ctl_array(id_control, hd_block,          &
     &                                   map_ctls, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
!
      type(map_rendering_controls), intent(inout), target :: map_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_control_block_array(id_control, hd_block,           &
     &                                   c_loc(map_ctls), c_buf,        &
     &                                   check_map_ctl_stract_c,        &
     &                                   num_map_ctl_c,                 &
     &                                   alloc_map_ctl_stract_c,        &
     &                                   append_maps_control_c,         &
     &                                   sel_read_each_map_ctl_c)
!
      end subroutine sel_read_maps_ctl_array
!
! -----------------------------------------------------------------------
!
      subroutine sel_write_maps_ctl_array(id_control, hd_block,         &
     &                                    map_ctls, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
      type(map_rendering_controls), intent(in), target :: map_ctls
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_write_control_block_array(id_control, hd_block,          &
     &                                   c_loc(map_ctls), c_buf,        &
     &                                   check_map_ctl_stract_c,        &
     &                                   num_map_ctl_c,                 &
     &                                   sel_write_each_map_ctl_c)
!
      end subroutine sel_write_maps_ctl_array
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_map_render_control(idx_in, hd_block, map_ctls)
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(map_rendering_controls), intent(inout), target :: map_ctls
!
!
      call append_maps_control_c(idx_in, hd_block, c_loc(map_ctls))
!
      end subroutine append_map_render_control
!
! -----------------------------------------------------------------------
!
      subroutine delete_map_render_control(idx_in, map_ctls)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      type(map_rendering_controls), intent(inout), target :: map_ctls
!
      type(map_rendering_controls), target :: tmp_psfs
!
      call delete_control_item_in_array(idx_in, c_loc(map_ctls),        &
     &                                  c_loc(tmp_psfs),                &
     &                                  num_map_ctl_c,                  &
     &                                  alloc_map_ctl_stract_c,         &
     &                                  dealloc_map_ctl_stract_c,       &
     &                                  dup_ctls_4_map_c)
!
      end subroutine delete_map_render_control
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine sel_read_each_map_ctl_c(idx, id_ctl, hd_block,         &
     &                                   blk_ptr, c_buf)
!
      use ctl_data_map_render_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(map_rendering_controls), pointer :: map_ctls
!
      call c_f_pointer(blk_ptr, map_ctls)
      call sel_read_ctl_map_rendering(idx, id_ctl, hd_block,            &
     &                                map_ctls%fname_map_ctl(idx),      &
     &                                map_ctls%map_ctl_struct(idx),     &
     &                                c_buf)
!
      end subroutine sel_read_each_map_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_each_map_ctl_c(idx, id_ctl, hd_block,        &
     &                                    blk_ptr, c_buf)
!
      use ctl_data_map_render_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(map_rendering_controls), pointer :: map_ctls
!
      call c_f_pointer(blk_ptr, map_ctls)
      call sel_write_ctl_map_rendering(idx, id_ctl, hd_block,           &
     &                                 map_ctls%fname_map_ctl(idx),     &
     &                                 map_ctls%map_ctl_struct(idx),    &
     &                                 c_buf)
!
      end subroutine sel_write_each_map_ctl_c
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_maps_control_c(idx_in, hd_block, blk_ptr)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(map_rendering_controls), target :: tmp_psfs
!
      call append_control_item_in_array(idx_in, hd_block,               &
     &                                  blk_ptr, c_loc(tmp_psfs),       &
     &                                  num_map_ctl_c,                  &
     &                                  alloc_map_ctl_stract_c,         &
     &                                  dealloc_map_ctl_stract_c,       &
     &                                  init_one_map_ctl_c,             &
     &                                  dup_ctls_4_map_c)
!
      end subroutine append_maps_control_c
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      function num_map_ctl_c(blk_ptr)
!
      integer(kind = kint) :: num_map_ctl_c
      type(c_ptr) :: blk_ptr
      type(map_rendering_controls), pointer :: map_ctls
!
      call c_f_pointer(blk_ptr, map_ctls)
      num_map_ctl_c = map_ctls%num_map_ctl
!
      end function num_map_ctl_c
!
!  ---------------------------------------------------------------------
!
      logical function check_map_ctl_stract_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
!
      type(map_rendering_controls), pointer :: map_ctls
!
      call c_f_pointer(blk_ptr, map_ctls)
      check_map_ctl_stract_c = allocated(map_ctls%map_ctl_struct)
!
      end function check_map_ctl_stract_c
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_map_ctl_stract_c(nitem, blk_ptr)
!
      integer(kind = kint), intent(in) :: nitem
      type(c_ptr) :: blk_ptr
!
      type(map_rendering_controls), pointer :: map_ctls
!
      call c_f_pointer(blk_ptr, map_ctls)
      call alloc_map_ctl_stract(nitem, map_ctls)
!
      end subroutine alloc_map_ctl_stract_c
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_map_ctl_stract_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(map_rendering_controls), pointer :: map_ctls
!
      call c_f_pointer(blk_ptr, map_ctls)
      call dealloc_map_ctl_stract(map_ctls)
!
      end subroutine dealloc_map_ctl_stract_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_one_map_ctl_c(idx, hd_block, blk_ptr)
!
      use ctl_data_map_rendering_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(map_rendering_controls), pointer :: map_ctls
!
      call c_f_pointer(blk_ptr, map_ctls)
      call init_map_control_label(hd_block,                             &
     &                            map_ctls%map_ctl_struct(idx))
      map_ctls%fname_map_ctl(idx) = 'NO_FILE'
!
      end subroutine init_one_map_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine dup_ctls_4_map_c(ist_org, ist_new, nitem,              &
     &                            org_ptr, new_ptr)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(c_ptr) :: org_ptr, new_ptr
      type(map_rendering_controls), pointer :: org_map_ctls
      type(map_rendering_controls), pointer :: new_map_ctls
!
      call c_f_pointer(org_ptr, org_map_ctls)
      call c_f_pointer(new_ptr, new_map_ctls)
      call dup_map_ctls_list(ist_org, ist_new, nitem,                   &
     &                       org_map_ctls, new_map_ctls)
!
      end subroutine dup_ctls_4_map_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_array_maps_IO_wrap
