!>@file   ctl_array_pvr_sect_IO_wrap.f90
!!@brief  module ctl_array_pvr_sect_IO_wrap
!!
!!@date  Programmed by H.Matsui in Dec. 2026
!
!>@brief control array IO for cross sections
!!
!!@verbatim
!!      subroutine sel_read_pvr_section_ctl_array(id_control, hd_block, &
!!     &                                          pvr_scts_c, c_buf)
!!      subroutine sel_write_pvr_section_ctl_array(id_control, hd_block,&
!!     &                                           pvr_scts_c, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len = kchara), intent(in) :: hd_block
!!        type(pvr_sections_ctl), intent(inout), target :: pvr_scts_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine append_pvr_section_ctl(idx_in, hd_block, pvr_scts_c)
!!      subroutine delete_pvr_section_ctl(idx_in, pvr_scts_c)
!!        integer(kind = kint), intent(in) :: idx_in
!!        character(len=kchara), intent(in) :: hd_block
!!        type(pvr_sections_ctl), intent(inout), target :: pvr_scts_c
!!@endverbatim
      module ctl_array_pvr_sect_IO_wrap
!
      use iso_c_binding
      use m_precision
!
      use m_machine_parameter
      use t_control_data_pvr_sections
!
      implicit  none
!
      private :: sel_read_each_pvr_sect_ctl_c
      private :: sel_write_each_pvr_sect_ctl_c
      private :: append_pvr_section_ctl_c
      private :: num_pvr_section_ctl_c
      private :: check_pcr_sections_ctl_c
      private :: alloc_pvr_sections_ctl_c
      private :: dealloc_pvr_sections_ctl_c
      private :: init_one_pvr_section_ctl_c
      private :: dup_pvr_sections_ctl_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine sel_read_pvr_section_ctl_array(id_control, hd_block,   &
     &                                          pvr_scts_c, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
!
      type(pvr_sections_ctl), intent(inout), target :: pvr_scts_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_control_block_array(id_control, hd_block,           &
     &                                   c_loc(pvr_scts_c), c_buf,      &
     &                                   check_pcr_sections_ctl_c,      &
     &                                   num_pvr_section_ctl_c,         &
     &                                   alloc_pvr_sections_ctl_c,      &
     &                                   append_pvr_section_ctl_c,      &
     &                                   sel_read_each_pvr_sect_ctl_c)
      if(pvr_scts_c%num_pvr_sect_ctl .gt. 0) &
     &   write(*,*) 'sel_read_pvr_section_ctl_array ', pvr_scts_c%fname_pvr_sect(1)
!
      end subroutine sel_read_pvr_section_ctl_array
!
! -----------------------------------------------------------------------
!
      subroutine sel_write_pvr_section_ctl_array(id_control, hd_block,  &
     &                                           pvr_scts_c, c_buf)
!
      use select_control_array_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len = kchara), intent(in) :: hd_block
      type(pvr_sections_ctl), intent(in), target :: pvr_scts_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
      if(pvr_scts_c%num_pvr_sect_ctl .gt. 0) &
     &   write(*,*) 'sel_write_pvr_section_ctl_array ', pvr_scts_c%fname_pvr_sect(1)
!
      call sel_write_control_block_array(id_control, hd_block,          &
     &                                   c_loc(pvr_scts_c), c_buf,      &
     &                                   check_pcr_sections_ctl_c,      &
     &                                   num_pvr_section_ctl_c,         &
     &                                   sel_write_each_pvr_sect_ctl_c)
!
      end subroutine sel_write_pvr_section_ctl_array
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_pvr_section_ctl(idx_in, hd_block, pvr_scts_c)
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(pvr_sections_ctl), intent(inout), target :: pvr_scts_c
!
!
      call append_pvr_section_ctl_c(idx_in, hd_block,                   &
     &                              c_loc(pvr_scts_c))
!
      end subroutine append_pvr_section_ctl
!
! -----------------------------------------------------------------------
!
      subroutine delete_pvr_section_ctl(idx_in, pvr_scts_c)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      type(pvr_sections_ctl), intent(inout), target :: pvr_scts_c
!
      type(pvr_sections_ctl), target :: tmp_psfs
!
      call delete_control_item_in_array(idx_in, c_loc(pvr_scts_c),      &
     &                                  c_loc(tmp_psfs),                &
     &                                  num_pvr_section_ctl_c,          &
     &                                  alloc_pvr_sections_ctl_c,       &
     &                                  dealloc_pvr_sections_ctl_c,     &
     &                                  dup_pvr_sections_ctl_c)
!
      end subroutine delete_pvr_section_ctl
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine sel_read_each_pvr_sect_ctl_c(idx, id_ctl, hd_block,    &
     &                                        blk_ptr, c_buf)
!
      use ctl_data_pvr_sect_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_sections_ctl), pointer :: pvr_scts_c
      integer(kind = kint) :: icount
!
      icount = idx
      if(icount .le. 0) icount = 1
      call c_f_pointer(blk_ptr, pvr_scts_c)
      call sel_read_pvr_section_ctl(idx, id_ctl, hd_block,              &
     &                              pvr_scts_c%fname_pvr_sect(icount),  &
     &                              pvr_scts_c%pvr_sect_ctl(icount),    &
     &                              c_buf)
!
      end subroutine sel_read_each_pvr_sect_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_each_pvr_sect_ctl_c(idx, id_ctl, hd_block,   &
     &                                         blk_ptr, c_buf)
!
      use ctl_data_pvr_sect_IO_wrap
!
      integer(kind = kint), intent(in) :: idx
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_sections_ctl), pointer :: pvr_scts_c
      integer(kind = kint) :: icount
!
      icount = idx
      if(icount .le. 0) icount = 1
      call c_f_pointer(blk_ptr, pvr_scts_c)
      call sel_write_pvr_section_ctl(idx, id_ctl, hd_block,             &
     &                              pvr_scts_c%fname_pvr_sect(icount),  &
     &                              pvr_scts_c%pvr_sect_ctl(icount),    &
     &                              c_buf)
!
      end subroutine sel_write_each_pvr_sect_ctl_c
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_pvr_section_ctl_c(idx_in, hd_block, blk_ptr)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(pvr_sections_ctl), target :: tmp_psfs
!
      call append_control_item_in_array(idx_in, hd_block,               &
     &                                  blk_ptr, c_loc(tmp_psfs),       &
     &                                  num_pvr_section_ctl_c,          &
     &                                  alloc_pvr_sections_ctl_c,       &
     &                                  dealloc_pvr_sections_ctl_c,     &
     &                                  init_one_pvr_section_ctl_c,     &
     &                                  dup_pvr_sections_ctl_c)
!
      end subroutine append_pvr_section_ctl_c
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      function num_pvr_section_ctl_c(blk_ptr)
!
      integer(kind = kint) :: num_pvr_section_ctl_c
      type(c_ptr) :: blk_ptr
      type(pvr_sections_ctl), pointer :: pvr_scts_c
!
      call c_f_pointer(blk_ptr, pvr_scts_c)
      num_pvr_section_ctl_c = pvr_scts_c%num_pvr_sect_ctl
!
      end function num_pvr_section_ctl_c
!
!  ---------------------------------------------------------------------
!
      logical function check_pcr_sections_ctl_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
!
      type(pvr_sections_ctl), pointer :: pvr_scts_c
!
      call c_f_pointer(blk_ptr, pvr_scts_c)
      check_pcr_sections_ctl_c = allocated(pvr_scts_c%pvr_sect_ctl)
!
      end function check_pcr_sections_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_pvr_sections_ctl_c(nitem, blk_ptr)
!
      integer(kind = kint), intent(in) :: nitem
      type(c_ptr) :: blk_ptr
!
      type(pvr_sections_ctl), pointer :: pvr_scts_c
!
      call c_f_pointer(blk_ptr, pvr_scts_c)
      call alloc_pvr_sections_ctl(nitem, pvr_scts_c)
!
      end subroutine alloc_pvr_sections_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_pvr_sections_ctl_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(pvr_sections_ctl), pointer :: pvr_scts_c
!
      call c_f_pointer(blk_ptr, pvr_scts_c)
      call dealloc_pvr_sections_ctl(pvr_scts_c)
!
      end subroutine dealloc_pvr_sections_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_one_pvr_section_ctl_c(idx, hd_block, blk_ptr)
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(pvr_sections_ctl), pointer :: pvr_scts_c
!
!
      call c_f_pointer(blk_ptr, pvr_scts_c)
      call init_pvr_section_ctl_label(hd_block,                         &
     &                                pvr_scts_c%pvr_sect_ctl(idx))
      pvr_scts_c%fname_pvr_sect(idx) = 'NO_FILE'
!
      end subroutine init_one_pvr_section_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine dup_pvr_sections_ctl_c(ist_org, ist_new, nitem,        &
     &                                  org_ptr, new_ptr)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(c_ptr) :: org_ptr, new_ptr
!
      type(pvr_sections_ctl), pointer :: org_pvr_sect_c
      type(pvr_sections_ctl), pointer :: new_pvr_sect_c
!
      call c_f_pointer(org_ptr, org_pvr_sect_c)
      call c_f_pointer(new_ptr, new_pvr_sect_c)
      call dup_pvr_section_ctls_list(ist_org, ist_new, nitem,           &
     &                               org_pvr_sect_c, new_pvr_sect_c)
!
      end subroutine dup_pvr_sections_ctl_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_array_pvr_sect_IO_wrap
