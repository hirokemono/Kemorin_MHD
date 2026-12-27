!>@file   ctl_array_pvr_isosurface_IO.f90
!!@brief  module ctl_array_pvr_isosurface_IO
!!
!!@date  Programmed by H.Matsui in Dec. 2026
!
!>@brief control array IO for cross sections
!!
!!@verbatim
!!      subroutine sel_read_pvr_isosurf_ctl_array(hd_block,             &
!!     &                                          pvr_isos_c, c_buf)
!!      subroutine sel_write_pvr_isosurf_ctl_array(hd_block,            &
!!     &                                           pvr_isos_c, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len = kchara), intent(in) :: hd_block
!!        type(pvr_isosurfs_ctl), intent(inout), target :: pvr_isos_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine append_pvr_isosurf_ctl(idx_in, hd_block, pvr_isos_c)
!!      subroutine delete_pvr_isosurf_ctl(idx_in, pvr_isos_c)
!!        integer(kind = kint), intent(in) :: idx_in
!!        character(len=kchara), intent(in) :: hd_block
!!        type(pvr_isosurfs_ctl), intent(inout), target :: pvr_isos_c
!!@endverbatim
      module ctl_array_pvr_isosurface_IO
!
      use iso_c_binding
      use m_precision
!
      use m_machine_parameter
      use t_control_data_pvr_isosurfs
!
      implicit  none
!
      private :: sel_read_ctl_pvr_isosurface_c
      private :: sel_write_ctl_pvr_isosurface_c
      private :: append_pvr_isosurf_ctl_c
      private :: num_pvr_isosurfaces_ctl_c
      private :: check_pvr_isosurface_ctl_c
      private :: alloc_pvr_isosurfs_ctl_c
      private :: dealloc_pvr_isosurfs_ctl_c
      private :: init_pvr_isosurf_ctl_label_c
      private :: dup_pvr_isosurfs_ctl_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine sel_read_pvr_isosurf_ctl_array(hd_block,               &
     &                                          pvr_isos_c, c_buf)
!
      use select_control_array_IO
!
      character(len = kchara), intent(in) :: hd_block
!
      type(pvr_isosurfs_ctl), intent(inout), target :: pvr_isos_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_control_block_array                                 &
     &                             (hd_block, c_loc(pvr_isos_c), c_buf, &
     &                              check_pvr_isosurface_ctl_c,         &
     &                              num_pvr_isosurfaces_ctl_c,          &
     &                              alloc_pvr_isosurfs_ctl_c,           &
     &                              append_pvr_isosurf_ctl_c,           &
     &                              sel_read_ctl_pvr_isosurface_c)
!
      end subroutine sel_read_pvr_isosurf_ctl_array
!
! -----------------------------------------------------------------------
!
      subroutine sel_write_pvr_isosurf_ctl_array(hd_block,              &
     &                                           pvr_isos_c, c_buf)
!
      use select_control_array_IO
!
      character(len = kchara), intent(in) :: hd_block
      type(pvr_isosurfs_ctl), intent(in), target :: pvr_isos_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_write_control_block_array                                &
     &                             (hd_block, c_loc(pvr_isos_c), c_buf, &
     &                              check_pvr_isosurface_ctl_c,         &
     &                              num_pvr_isosurfaces_ctl_c,          &
     &                              sel_write_ctl_pvr_isosurface_c)
!
      end subroutine sel_write_pvr_isosurf_ctl_array
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_pvr_isosurf_ctl(idx_in, hd_block, pvr_isos_c)
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(pvr_isosurfs_ctl), intent(inout), target :: pvr_isos_c
!
!
      call append_pvr_isosurf_ctl_c(idx_in, hd_block,                   &
     &                              c_loc(pvr_isos_c))
!
      end subroutine append_pvr_isosurf_ctl
!
! -----------------------------------------------------------------------
!
      subroutine delete_pvr_isosurf_ctl(idx_in, pvr_isos_c)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      type(pvr_isosurfs_ctl), intent(inout), target :: pvr_isos_c
!
      type(pvr_isosurfs_ctl), target :: tmp_isos
!
      call delete_control_item_in_array(idx_in, c_loc(pvr_isos_c),      &
     &                                  c_loc(tmp_isos),                &
     &                                  num_pvr_isosurfaces_ctl_c,      &
     &                                  alloc_pvr_isosurfs_ctl_c,       &
     &                                  dealloc_pvr_isosurfs_ctl_c,     &
     &                                  dup_pvr_isosurfs_ctl_c)
!
      end subroutine delete_pvr_isosurf_ctl
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine sel_read_ctl_pvr_isosurface_c(idx, hd_block,           &
     &                                         blk_ptr, c_buf)
!
      use ctl_file_pvr_isosurface_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_isosurfs_ctl), pointer :: pvr_isos_c
      integer(kind = kint) :: icount
!
      icount = idx
      if(icount .le. 0) icount = 1
      call c_f_pointer(blk_ptr, pvr_isos_c)
      call sel_read_ctl_pvr_isosurface                                  &
     &   (idx, hd_block, pvr_isos_c%fname_pvr_isosurf_ctl(icount),      &
     &                   pvr_isos_c%pvr_iso_ctl(icount), c_buf)
!
      end subroutine sel_read_ctl_pvr_isosurface_c
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_pvr_isosurface_c(idx, hd_block,          &
     &                                          blk_ptr, c_buf)
!
      use ctl_file_pvr_isosurface_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_isosurfs_ctl), pointer :: pvr_isos_c
      integer(kind = kint) :: icount
!
      icount = idx
      if(icount .le. 0) icount = 1
      call c_f_pointer(blk_ptr, pvr_isos_c)
      call sel_write_ctl_pvr_isosurface                                 &
     &   (idx, hd_block, pvr_isos_c%fname_pvr_isosurf_ctl(icount),      &
     &                   pvr_isos_c%pvr_iso_ctl(icount), c_buf)
!
      end subroutine sel_write_ctl_pvr_isosurface_c
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_pvr_isosurf_ctl_c(idx_in, hd_block, blk_ptr)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(pvr_isosurfs_ctl), target :: tmp_isos
!
      call append_control_item_in_array(idx_in, hd_block,               &
     &                                  blk_ptr, c_loc(tmp_isos),       &
     &                                  num_pvr_isosurfaces_ctl_c,      &
     &                                  alloc_pvr_isosurfs_ctl_c,       &
     &                                  dealloc_pvr_isosurfs_ctl_c,     &
     &                                  init_pvr_isosurf_ctl_label_c,   &
     &                                  dup_pvr_isosurfs_ctl_c)
!
      end subroutine append_pvr_isosurf_ctl_c
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      function num_pvr_isosurfaces_ctl_c(blk_ptr)
!
      integer(kind = kint) :: num_pvr_isosurfaces_ctl_c
      type(c_ptr) :: blk_ptr
      type(pvr_isosurfs_ctl), pointer :: pvr_isos_c
!
      call c_f_pointer(blk_ptr, pvr_isos_c)
      num_pvr_isosurfaces_ctl_c = pvr_isos_c%num_pvr_iso_ctl
!
      end function num_pvr_isosurfaces_ctl_c
!
!  ---------------------------------------------------------------------
!
      logical function check_pvr_isosurface_ctl_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
!
      type(pvr_isosurfs_ctl), pointer :: pvr_isos_c
!
      call c_f_pointer(blk_ptr, pvr_isos_c)
      check_pvr_isosurface_ctl_c = allocated(pvr_isos_c%pvr_iso_ctl)
!
      end function check_pvr_isosurface_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_pvr_isosurfs_ctl_c(nitem, blk_ptr)
!
      integer(kind = kint), intent(in) :: nitem
      type(c_ptr) :: blk_ptr
!
      type(pvr_isosurfs_ctl), pointer :: pvr_isos_c
!
      call c_f_pointer(blk_ptr, pvr_isos_c)
      call alloc_pvr_isosurfs_ctl(nitem, pvr_isos_c)
!
      end subroutine alloc_pvr_isosurfs_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_pvr_isosurfs_ctl_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(pvr_isosurfs_ctl), pointer :: pvr_isos_c
!
      call c_f_pointer(blk_ptr, pvr_isos_c)
      call dealloc_pvr_isosurfs_ctl(pvr_isos_c)
!
      end subroutine dealloc_pvr_isosurfs_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_pvr_isosurf_ctl_label_c(idx, hd_block, blk_ptr)
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(pvr_isosurfs_ctl), pointer :: pvr_isos_c
!
!
      call c_f_pointer(blk_ptr, pvr_isos_c)
      call init_pvr_isosurface_ctl_label(hd_block,                      &
     &                                   pvr_isos_c%pvr_iso_ctl(idx))
      pvr_isos_c%fname_pvr_isosurf_ctl(idx) = 'NO_FILE'
!
      end subroutine init_pvr_isosurf_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      subroutine dup_pvr_isosurfs_ctl_c(ist_org, ist_new, nitem,        &
     &                                  org_ptr, new_ptr)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(c_ptr) :: org_ptr, new_ptr
!
      type(pvr_isosurfs_ctl), pointer :: org_pvr_isos_c
      type(pvr_isosurfs_ctl), pointer :: new_pvr_isos_c
!
      call c_f_pointer(org_ptr, org_pvr_isos_c)
      call c_f_pointer(new_ptr, new_pvr_isos_c)
      call dup_pvr_isosurfs_ctl(ist_org, ist_new, nitem,                &
     &                          org_pvr_isos_c, new_pvr_isos_c)
!
      end subroutine dup_pvr_isosurfs_ctl_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_array_pvr_isosurface_IO
