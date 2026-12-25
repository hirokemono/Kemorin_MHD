!>@file   ctl_array_volume_spectr_IO.f90
!!@brief  module ctl_array_volume_spectr_IO
!!
!!@date  Programmed by H.Matsui in Dec. 2026
!
!>@brief control array IO for volume spectr
!!
!!@verbatim
!!      subroutine sel_read_vol_spectr_ctl_array(hd_block,              &
!!     &                                         vol_spec_ctls, c_buf)
!!      subroutine sel_write_vol_spectr_ctl_array(hd_block,             &
!!     &                                          vol_spec_ctls, c_buf)
!!        character(len = kchara), intent(in) :: hd_block
!!        type(vol_spectr_controls), intent(inout), target              &
!!     &                                         :: vol_spec_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine append_volume_spectr_ctl(idx_in, hd_block,           &
!!     &                                    vol_spec_ctls)
!!      subroutine delete_volume_spectr_ctl(idx_in, vol_spec_ctls)
!!        integer(kind = kint), intent(in) :: idx_in
!!        character(len=kchara), intent(in) :: hd_block
!!        type(vol_spectr_controls), intent(inout), target              &
!!     &                                         :: vol_spec_ctls
!!@endverbatim
      module ctl_array_volume_spectr_IO
!
      use iso_c_binding
      use m_precision
!
      use m_machine_parameter
      use t_ctl_array_sph_vol_spectr
!
      implicit  none
!
      private :: sel_read_ctl_file_vol_spec_c
      private :: sel_write_ctl_file_vol_spec_c
      private :: append_volume_spectr_ctl_c
      private :: num_volume_spectr_ctls_c
      private :: check_volume_spectr_ctls_c
      private :: alloc_vol_spectr_controls_c
      private :: dealloc_vol_spectr_controls_c
      private :: init_each_vol_spectr_labels_c
      private :: dup_vol_sprctr_ctls_list_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine sel_read_vol_spectr_ctl_array(hd_block,                &
     &                                         vol_spec_ctls, c_buf)
!
      use select_control_array_IO
!
      character(len = kchara), intent(in) :: hd_block
!
      type(vol_spectr_controls), intent(inout), target :: vol_spec_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_control_block_array(hd_block,                       &
     &                                  c_loc(vol_spec_ctls), c_buf,    &
     &                                  check_volume_spectr_ctls_c,     &
     &                                  num_volume_spectr_ctls_c,       &
     &                                  alloc_vol_spectr_controls_c,    &
     &                                  append_volume_spectr_ctl_c,     &
     &                                  sel_read_ctl_file_vol_spec_c)
!
      end subroutine sel_read_vol_spectr_ctl_array
!
! -----------------------------------------------------------------------
!
      subroutine sel_write_vol_spectr_ctl_array(hd_block,               &
     &                                          vol_spec_ctls, c_buf)
!
      use select_control_array_IO
!
      character(len = kchara), intent(in) :: hd_block
      type(vol_spectr_controls), intent(in), target :: vol_spec_ctls
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_write_control_block_array(hd_block,                      &
     &                                   c_loc(vol_spec_ctls), c_buf,   &
     &                                   check_volume_spectr_ctls_c,    &
     &                                   num_volume_spectr_ctls_c,      &
     &                                   sel_write_ctl_file_vol_spec_c)
!
      end subroutine sel_write_vol_spectr_ctl_array
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_volume_spectr_ctl(idx_in, hd_block,             &
     &                                    vol_spec_ctls)
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(vol_spectr_controls), intent(inout), target :: vol_spec_ctls
!
      call append_volume_spectr_ctl_c(idx_in, hd_block,                 &
     &                                c_loc(vol_spec_ctls))
!
      end subroutine append_volume_spectr_ctl
!
! -----------------------------------------------------------------------
!
      subroutine delete_volume_spectr_ctl(idx_in, vol_spec_ctls)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      type(vol_spectr_controls), intent(inout), target :: vol_spec_ctls
!
      type(vol_spectr_controls), target :: tmp_psfs
!
      call delete_control_item_in_array(idx_in, c_loc(vol_spec_ctls),   &
     &                                  c_loc(tmp_psfs),                &
     &                                  num_volume_spectr_ctls_c,       &
     &                                  alloc_vol_spectr_controls_c,    &
     &                                  dealloc_vol_spectr_controls_c,  &
     &                                  dup_vol_sprctr_ctls_list_c)
!
      end subroutine delete_volume_spectr_ctl
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine sel_read_ctl_file_vol_spec_c(idx, hd_block,            &
     &                                        blk_ptr, c_buf)
!
      use ctl_file_volume_spectr_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(vol_spectr_controls), pointer :: vol_spec_ctls
!
      call c_f_pointer(blk_ptr, vol_spec_ctls)
      call sel_read_ctl_file_vol_spectr(idx, hd_block,                  &
     &                              vol_spec_ctls%fname_vspec_ctl(idx), &
     &                              vol_spec_ctls%v_pwr(idx), c_buf)
!
      end subroutine sel_read_ctl_file_vol_spec_c
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_file_vol_spec_c(idx, hd_block,           &
     &                                         blk_ptr, c_buf)
!
      use ctl_file_volume_spectr_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(vol_spectr_controls), pointer :: vol_spec_ctls
!
      call c_f_pointer(blk_ptr, vol_spec_ctls)
      call sel_write_ctl_file_vol_spectr(idx, hd_block,                 &
     &                              vol_spec_ctls%fname_vspec_ctl(idx), &
     &                              vol_spec_ctls%v_pwr(idx), c_buf)
!
      end subroutine sel_write_ctl_file_vol_spec_c
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_volume_spectr_ctl_c(idx_in, hd_block, blk_ptr)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(vol_spectr_controls), target :: tmp_meqs
!
      call append_control_item_in_array(idx_in, hd_block,               &
     &                                  blk_ptr, c_loc(tmp_meqs),       &
     &                                  num_volume_spectr_ctls_c,       &
     &                                  alloc_vol_spectr_controls_c,    &
     &                                  dealloc_vol_spectr_controls_c,  &
     &                                  init_each_vol_spectr_labels_c,  &
     &                                  dup_vol_sprctr_ctls_list_c)
!
      end subroutine append_volume_spectr_ctl_c
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      function num_volume_spectr_ctls_c(blk_ptr)
!
      integer(kind = kint) :: num_volume_spectr_ctls_c
      type(c_ptr) :: blk_ptr
      type(vol_spectr_controls), pointer :: vol_spec_ctls
!
      call c_f_pointer(blk_ptr, vol_spec_ctls)
      num_volume_spectr_ctls_c = vol_spec_ctls%num_vspec_ctl
!
      end function num_volume_spectr_ctls_c
!
!  ---------------------------------------------------------------------
!
      logical function check_volume_spectr_ctls_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
!
      type(vol_spectr_controls), pointer :: vol_spec_ctls
!
      call c_f_pointer(blk_ptr, vol_spec_ctls)
      check_volume_spectr_ctls_c = allocated(vol_spec_ctls%v_pwr)
!
      end function check_volume_spectr_ctls_c
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_vol_spectr_controls_c(nitem, blk_ptr)
!
      integer(kind = kint), intent(in) :: nitem
      type(c_ptr) :: blk_ptr
!
      type(vol_spectr_controls), pointer :: vol_spec_ctls
!
      call c_f_pointer(blk_ptr, vol_spec_ctls)
      call alloc_vol_spectr_controls(nitem, vol_spec_ctls)
!
      end subroutine alloc_vol_spectr_controls_c
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_vol_spectr_controls_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(vol_spectr_controls), pointer :: vol_spec_ctls
!
      call c_f_pointer(blk_ptr, vol_spec_ctls)
      call dealloc_vol_spectr_controls(vol_spec_ctls)
!
      end subroutine dealloc_vol_spectr_controls_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_each_vol_spectr_labels_c(idx, hd_block, blk_ptr)
!
      use t_ctl_data_sph_vol_spectr
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(vol_spectr_controls), pointer :: vol_spec_ctls
!
      call c_f_pointer(blk_ptr, vol_spec_ctls)
      call init_each_vol_spectr_labels(hd_block,                        &
     &                                 vol_spec_ctls%v_pwr(idx))
      vol_spec_ctls%fname_vspec_ctl(idx) = 'NO_FILE'
!
      end subroutine init_each_vol_spectr_labels_c
!
!  ---------------------------------------------------------------------
!
      subroutine dup_vol_sprctr_ctls_list_c(ist_org, ist_new, nitem,    &
     &                                      org_ptr, new_ptr)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(c_ptr) :: org_ptr, new_ptr
      type(vol_spectr_controls), pointer :: org_v_specs
      type(vol_spectr_controls), pointer :: new_v_specs
!
      call c_f_pointer(org_ptr, org_v_specs)
      call c_f_pointer(new_ptr, new_v_specs)
      call dup_vol_sprctr_ctls_list(ist_org, ist_new, nitem,            &
     &                              org_v_specs, new_v_specs)
!
      end subroutine dup_vol_sprctr_ctls_list_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_array_volume_spectr_IO
