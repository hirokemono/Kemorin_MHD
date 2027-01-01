!>@file   ctl_array_psf_compare_IO.f90
!!@brief  module ctl_array_psf_compare_IO
!!
!!@date  Programmed by H.Matsui in Dec. 2026
!
!>@brief control array IO for monitor at mid-depth in equator
!!
!!@verbatim
!!      subroutine sel_read_psf_compare_ctl_array(hd_block,             &
!!     &                                          pcmp_ctls, c_buf)
!!        character(len = kchara), intent(in) :: hd_block
!!        type(psf_compare_controls), intent(inout), target :: pcmp_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine append_psf_compare_ctls(idx_in, hd_block, pcmp_ctls)
!!      subroutine delete_psf_compare_ctls(idx_in, pcmp_ctls)
!!        integer(kind = kint), intent(in) :: idx_in
!!        character(len=kchara), intent(in) :: hd_block
!!        type(psf_compare_controls), intent(inout), target :: pcmp_ctls
!!@endverbatim
      module ctl_array_psf_compare_IO
!
      use iso_c_binding
      use m_precision
!
      use m_machine_parameter
      use t_ctl_data_psf_compares
!
      implicit  none
!
!>        Control file name
      character(len = kchara), parameter, private                       &
     &             :: fname_ctl_psf_compare = 'control_compare_psf'
!>        Control file ID
      integer(kind = kint), parameter, private :: id_control = 11
!
      character(len=kchara), parameter, private                         &
     &             :: hd_compare_psf_file = 'compare_surface_file'
!
!
      private :: sel_read_ctl_file_mid_eq_c
      private :: append_psf_compare_ctls_c
      private :: num_psf_compare_ctls_c
      private :: check_psf_compare_ctls_c
      private :: alloc_psf_compares_ctl_c
      private :: dealloc_psf_compares_ctl_c
      private :: init_psf_compare_ctl_label_c
      private :: dup_psf_compare_ctls_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_ctl_file_psf_compares(my_rank, psf_compares)
!
      use skip_comment_f
!
      integer, intent(in) :: my_rank
      type(psf_compare_controls), intent(inout) :: psf_compares
!
      type(buffer_for_control) :: c_buf1
!
!
      call init_buffer_for_control(id_control, fname_ctl_psf_compare,   &
     &                             izero, c_buf1)
      if(my_rank .eq. 0) then
        open(c_buf1%id_file, file=c_buf1%file_name, status='old')
        do
          call load_one_line_from_control                               &
     &       (c_buf1%id_file, hd_compare_psf_file, c_buf1)
          if(c_buf1%iend .gt. 0) exit
!
          call sel_read_psf_compare_ctl_array(hd_compare_psf_file,      &
     &                                    psf_compares, c_buf1)
!
          if(psf_compares%i_psf_compare_list .gt. 0) exit
        end do
        close(c_buf1%id_file)
      end if
      if(c_buf1%iend .gt. 0) stop 'control file is broken'
!
      end subroutine read_ctl_file_psf_compares
!
!   --------------------------------------------------------------------
!
      subroutine sel_read_psf_compare_ctl_array(hd_block,               &
     &                                          pcmp_ctls, c_buf)
!
      use select_control_array_IO
!
      character(len = kchara), intent(in) :: hd_block
!
      type(psf_compare_controls), intent(inout), target :: pcmp_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call sel_read_control_block_array                                 &
     &                              (hd_block, c_loc(pcmp_ctls), c_buf, &
     &                                check_psf_compare_ctls_c,         &
     &                                num_psf_compare_ctls_c,           &
     &                                alloc_psf_compares_ctl_c,         &
     &                                append_psf_compare_ctls_c,        &
     &                                sel_read_ctl_file_mid_eq_c)
!
      end subroutine sel_read_psf_compare_ctl_array
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_psf_compare_ctls(idx_in, hd_block, pcmp_ctls)
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(psf_compare_controls), intent(inout), target :: pcmp_ctls
!
      call append_psf_compare_ctls_c(idx_in, hd_block, c_loc(pcmp_ctls))
!
      end subroutine append_psf_compare_ctls
!
! -----------------------------------------------------------------------
!
      subroutine delete_psf_compare_ctls(idx_in, pcmp_ctls)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      type(psf_compare_controls), intent(inout), target :: pcmp_ctls
!
      type(psf_compare_controls), target :: tmp_psfs
!
      call delete_control_item_in_array(idx_in, c_loc(pcmp_ctls),       &
     &                                  c_loc(tmp_psfs),                &
     &                                  num_psf_compare_ctls_c,         &
     &                                  alloc_psf_compares_ctl_c,       &
     &                                  dealloc_psf_compares_ctl_c,     &
     &                                  dup_psf_compare_ctls_c)
!
      end subroutine delete_psf_compare_ctls
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine sel_read_ctl_file_mid_eq_c(idx, hd_block,              &
     &                                      blk_ptr, c_buf)
!
      use ctl_file_psf_compare_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(psf_compare_controls), pointer :: pcmp_ctls
!
      call c_f_pointer(blk_ptr, pcmp_ctls)
      call sel_read_ctl_file_psf_compare(idx, hd_block,                 &
     &                                  pcmp_ctls%psf_file_ctls(idx),   &
     &                                  pcmp_ctls%psf_cmp_ctls(idx),    &
     &                                  c_buf)
!
      end subroutine sel_read_ctl_file_mid_eq_c
!
!  ---------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine append_psf_compare_ctls_c(idx_in, hd_block, blk_ptr)
!
      use control_array_updates
!
      integer(kind = kint), intent(in) :: idx_in
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(psf_compare_controls), target :: tmp_ctls
!
      call append_control_item_in_array(idx_in, hd_block,               &
     &                                  blk_ptr, c_loc(tmp_ctls),       &
     &                                  num_psf_compare_ctls_c,         &
     &                                  alloc_psf_compares_ctl_c,       &
     &                                  dealloc_psf_compares_ctl_c,     &
     &                                  init_psf_compare_ctl_label_c,   &
     &                                  dup_psf_compare_ctls_c)
!
      end subroutine append_psf_compare_ctls_c
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      function num_psf_compare_ctls_c(blk_ptr)
!
      integer(kind = kint) :: num_psf_compare_ctls_c
      type(c_ptr) :: blk_ptr
      type(psf_compare_controls), pointer :: pcmp_ctls
!
      call c_f_pointer(blk_ptr, pcmp_ctls)
      num_psf_compare_ctls_c = pcmp_ctls%num_psf_cmp
!
      end function num_psf_compare_ctls_c
!
!  ---------------------------------------------------------------------
!
      logical function check_psf_compare_ctls_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
!
      type(psf_compare_controls), pointer :: pcmp_ctls
!
      call c_f_pointer(blk_ptr, pcmp_ctls)
      check_psf_compare_ctls_c = allocated(pcmp_ctls%psf_cmp_ctls)
!
      end function check_psf_compare_ctls_c
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_psf_compares_ctl_c(nitem, blk_ptr)
!
      integer(kind = kint), intent(in) :: nitem
      type(c_ptr) :: blk_ptr
!
      type(psf_compare_controls), pointer :: pcmp_ctls
!
      call c_f_pointer(blk_ptr, pcmp_ctls)
      call alloc_psf_compares_ctl(nitem, pcmp_ctls)
!
      end subroutine alloc_psf_compares_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_psf_compares_ctl_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(psf_compare_controls), pointer :: pcmp_ctls
!
      call c_f_pointer(blk_ptr, pcmp_ctls)
      call dealloc_psf_compares_ctl(pcmp_ctls)
!
      end subroutine dealloc_psf_compares_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_psf_compare_ctl_label_c(idx, hd_block, blk_ptr)
!
      use ctl_data_isosurface_IO
!
      integer(kind = kint), intent(in) :: idx
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(psf_compare_controls), pointer :: pcmp_ctls
!
      call c_f_pointer(blk_ptr, pcmp_ctls)
      call init_ctl_data_psf_compare(hd_block,                          &
     &                               pcmp_ctls%psf_cmp_ctls(idx))
      pcmp_ctls%psf_file_ctls(idx) = 'NO_FILE'
!
      end subroutine init_psf_compare_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      subroutine dup_psf_compare_ctls_c(ist_org, ist_new, nitem,        &
     &                                  org_ptr, new_ptr)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(c_ptr) :: org_ptr, new_ptr
      type(psf_compare_controls), pointer :: org_psf_comp_c
      type(psf_compare_controls), pointer :: new_psf_comp_c
!
      call c_f_pointer(org_ptr, org_psf_comp_c)
      call c_f_pointer(new_ptr, new_psf_comp_c)
      call dup_psf_compare_ctls(ist_org, ist_new, nitem,                &
     &                          org_psf_comp_c, new_psf_comp_c)
!
      end subroutine dup_psf_compare_ctls_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_array_psf_compare_IO
