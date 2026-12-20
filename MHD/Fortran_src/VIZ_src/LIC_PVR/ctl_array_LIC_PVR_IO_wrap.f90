!>@file   ctl_array_LIC_PVR_IO_wrap.f90
!!@brief  module ctl_array_LIC_PVR_IO_wrap
!!
!!@date  Programmed by H.Matsui in Dec. 2026
!
!>@brief control array IO for volume renderings
!!
!!@verbatim
!!      subroutine sel_read_lic_pvr_ctl_array(id_control, hd_block,     &
!!     &                                        lic_pvr_ctls, c_buf)
!!      subroutine sel_write_lic_pvr_ctl_array(id_control, hd_block,    &
!!     &                                       lic_pvr_ctls, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len = kchara), intent(in) :: hd_block
!!        type(lic_rendering_controls), intent(inout), target           &
!!                                            :: lic_pvr_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine sel_read_each_lic_pvr_ctl(idx, id_ctl, hd_block,     &
!!     &                                     blk_ptr, c_buf)
!!        integer(kind = kint), intent(in) :: idx
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        type(lic_rendering_controls), intent(in), target              &
!!                                          :: lic_pvr_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine append_lic_pvr_control(idx_in, hd_block,             &
!!     &                                  lic_pvr_ctls)
!!      subroutine delete_lic_pvr_control(idx_in, lic_pvr_ctls)
!!        integer(kind = kint), intent(in) :: idx_in
!!        character(len=kchara), intent(in) :: hd_block
!!        type(lic_rendering_controls), intent(in), target              &
!!                                          :: lic_pvr_ctls
!!@endverbatim
      module ctl_array_LIC_PVR_IO_wrap
!
      use iso_c_binding
      use m_precision
!
      use m_machine_parameter
      use t_control_array_LIC_PVRs
!
      implicit  none
!
      private :: sel_read_each_lic_pvr_ctl_c
      private :: sel_write_each_lic_pvr_ctl_c
      private :: append_lic_pvr_control_c
      private :: num_lic_pvr_controls_c
      private :: check_lic_pvr_controls_c
      private :: alloc_lic_pvr_ctl_struct_c
      private :: dealloc_lic_pvr_ctl_struct_c
      private :: init_lic_pvr_ctl_label_c
      private :: dup_lic_pvr_ctls_list_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine sel_read_lic_pvr_ctl_array(id_control, hd_block,       &
     &                                      lic_pvr_ctls, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
!
      type(lic_rendering_controls), intent(inout), target               &
                                               :: lic_pvr_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_control_block_array(id_control, hd_block,           &
     &                                   c_loc(lic_pvr_ctls), c_buf,    &
     &                                   check_lic_pvr_controls_c,      &
     &                                   num_lic_pvr_controls_c,        &
     &                                   alloc_lic_pvr_ctl_struct_c,    &
     &                                   append_lic_pvr_control_c,      &
     &                                   sel_read_each_lic_pvr_ctl_c)
!
      end subroutine sel_read_lic_pvr_ctl_array
!
! -----------------------------------------------------------------------
!
      subroutine sel_write_lic_pvr_ctl_array(id_control, hd_block,      &
     &                                       lic_pvr_ctls, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
      type(lic_rendering_controls), intent(in), target                  &
                                          :: lic_pvr_ctls
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_write_control_block_array(id_control, hd_block,          &
     &                                   c_loc(lic_pvr_ctls), c_buf,    &
     &                                   check_lic_pvr_controls_c,      &
     &                                   num_lic_pvr_controls_c,        &
     &                                   sel_write_each_lic_pvr_ctl_c)
!
      end subroutine sel_write_lic_pvr_ctl_array
!
! -----------------------------------------------------------------------
!
      subroutine sel_read_each_lic_pvr_ctl(idx, id_ctl, hd_block,       &
     &                                     lic_pvr_ctls, c_buf)
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(lic_rendering_controls), intent(in), target                  &
                                          :: lic_pvr_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: icount
!
      icount = idx
      if(icount .le. 0) icount = 1
      call sel_read_each_lic_pvr_ctl_c(icount, id_ctl, hd_block,        &
     &                                 c_loc(lic_pvr_ctls), c_buf)
!
      end subroutine sel_read_each_lic_pvr_ctl
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_lic_pvr_control(idx_in, hd_block,               &
     &                                  lic_pvr_ctls)
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(lic_rendering_controls), intent(inout), target               &
                                               :: lic_pvr_ctls
!
!
      call append_lic_pvr_control_c(idx_in, hd_block,                   &
     &                              c_loc(lic_pvr_ctls))
!
      end subroutine append_lic_pvr_control
!
! -----------------------------------------------------------------------
!
      subroutine delete_lic_pvr_control(idx_in, lic_pvr_ctls)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      type(lic_rendering_controls), intent(inout), target               &
                                               :: lic_pvr_ctls
!
      type(lic_rendering_controls), target :: tmp_psfs
!
      call delete_control_item_in_array(idx_in, c_loc(lic_pvr_ctls),    &
     &                                  c_loc(tmp_psfs),                &
     &                                  num_lic_pvr_controls_c,         &
     &                                  alloc_lic_pvr_ctl_struct_c,     &
     &                                  dealloc_lic_pvr_ctl_struct_c,   &
     &                                  dup_lic_pvr_ctls_list_c)
!
      end subroutine delete_lic_pvr_control
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine sel_read_each_lic_pvr_ctl_c(idx, id_ctl, hd_block,     &
     &                                       blk_ptr, c_buf)
!
      use ctl_data_LIC_PVR_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(lic_rendering_controls), pointer :: lic_pvr_ctls
      integer(kind = kint) :: icount
!
      icount = idx
      if(icount .le. 0) icount = 1
      call c_f_pointer(blk_ptr, lic_pvr_ctls)
      call sel_read_ctl_block_lic_pvr(id_ctl, hd_block,                 &
     &                              lic_pvr_ctls%fname_lic_pvr(icount), &
     &                              lic_pvr_ctls%lic_pvr_c(icount),     &
     &                              c_buf)
!
      end subroutine sel_read_each_lic_pvr_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_each_lic_pvr_ctl_c(idx, id_ctl, hd_block,    &
     &                                        blk_ptr, c_buf)
!
      use ctl_data_LIC_PVR_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(lic_rendering_controls), pointer :: lic_pvr_ctls
      integer(kind = kint) :: icount
!
      icount = idx
      if(icount .le. 0) icount = 1
      call c_f_pointer(blk_ptr, lic_pvr_ctls)
      call sel_write_ctl_block_lic_pvr(id_ctl, hd_block,                &
     &                             lic_pvr_ctls%fname_lic_pvr(icount),  &
     &                             lic_pvr_ctls%lic_pvr_c(icount),      &
     &                             c_buf)
!
      end subroutine sel_write_each_lic_pvr_ctl_c
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_lic_pvr_control_c(idx_in, hd_block, blk_ptr)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(lic_rendering_controls), target :: tmp_psfs
!
      call append_control_item_in_array(idx_in, hd_block,               &
     &                                  blk_ptr, c_loc(tmp_psfs),       &
     &                                  num_lic_pvr_controls_c,         &
     &                                  alloc_lic_pvr_ctl_struct_c,     &
     &                                  dealloc_lic_pvr_ctl_struct_c,   &
     &                                  init_lic_pvr_ctl_label_c,       &
     &                                  dup_lic_pvr_ctls_list_c)
!
      end subroutine append_lic_pvr_control_c
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      function num_lic_pvr_controls_c(blk_ptr)
!
      integer(kind = kint) :: num_lic_pvr_controls_c
      type(c_ptr) :: blk_ptr
      type(lic_rendering_controls), pointer :: lic_pvr_ctls
!
      call c_f_pointer(blk_ptr, lic_pvr_ctls)
      num_lic_pvr_controls_c = lic_pvr_ctls%num_lic_ctl
!
      end function num_lic_pvr_controls_c
!
!  ---------------------------------------------------------------------
!
      logical function check_lic_pvr_controls_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
!
      type(lic_rendering_controls), pointer :: lic_pvr_ctls
!
      call c_f_pointer(blk_ptr, lic_pvr_ctls)
      check_lic_pvr_controls_c = allocated(lic_pvr_ctls%lic_pvr_c)
!
      end function check_lic_pvr_controls_c
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_lic_pvr_ctl_struct_c(nitem, blk_ptr)
!
      integer(kind = kint), intent(in) :: nitem
      type(c_ptr) :: blk_ptr
!
      type(lic_rendering_controls), pointer :: lic_pvr_ctls
!
      call c_f_pointer(blk_ptr, lic_pvr_ctls)
      call alloc_lic_pvr_ctl_struct(nitem, lic_pvr_ctls)
!
      end subroutine alloc_lic_pvr_ctl_struct_c
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_lic_pvr_ctl_struct_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(lic_rendering_controls), pointer :: lic_pvr_ctls
!
      call c_f_pointer(blk_ptr, lic_pvr_ctls)
      call dealloc_lic_pvr_ctl_struct(lic_pvr_ctls)
!
      end subroutine dealloc_lic_pvr_ctl_struct_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_lic_pvr_ctl_label_c(idx, hd_block, blk_ptr)
!
      use t_control_data_LIC_PVR
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(lic_rendering_controls), pointer :: lic_pvr_ctls
!
!
      call c_f_pointer(blk_ptr, lic_pvr_ctls)
      call init_lic_pvr_ctl_label(hd_block,                             &
     &                            lic_pvr_ctls%lic_pvr_c(idx))
      lic_pvr_ctls%fname_lic_pvr(idx) = 'NO_FILE'
!
      end subroutine init_lic_pvr_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      subroutine dup_lic_pvr_ctls_list_c(ist_org, ist_new, nitem,       &
     &                                   org_ptr, new_ptr)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(c_ptr) :: org_ptr, new_ptr
!
      type(lic_rendering_controls), pointer :: org_lics_c
      type(lic_rendering_controls), pointer :: new_lics_c
!
      call c_f_pointer(org_ptr, org_lics_c)
      call c_f_pointer(new_ptr, new_lics_c)
      call dup_lic_pvr_ctls_list(ist_org, ist_new, nitem,               &
     &                           org_lics_c, new_lics_c)
!
      end subroutine dup_lic_pvr_ctls_list_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_array_LIC_PVR_IO_wrap
