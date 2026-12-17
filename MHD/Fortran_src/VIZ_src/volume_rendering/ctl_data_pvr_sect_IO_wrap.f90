!>@file   ctl_data_pvr_sect_IO_wrap.f90
!!        module ctl_data_pvr_sect_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in Dec. 2026
!!
!>@brief  control block IO for cross sectioning
!!
!!@verbatim
!!      subroutine sel_read_pvr_section_ctl(icount, id_ctl, hd_block,   &
!!     &                                file_name, pvr_sect_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(pvr_section_ctl), intent(inout), target :: pvr_sect_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_pvr_section_ctl(icount, id_ctl, hd_block,  &
!!     &                                 file_name, pvr_sect_ctl, c_buf)
!!      subroutine write_ctl_file_pvr_sectioning(id_ctl, file_name,     &
!!     &                                         pvr_sect_ctl)
!!        integer(kind = kint), intent(in) :: icount
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(pvr_section_ctl), intent(inout), target :: pvr_sect_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!!! example of control for Kemo's surface rendering
!!
!!  begin cross_section_ctl
!!    section_file_prefix    'psf'
!!    section_file_format     ucd
!!
!!    begin surface_define
!!      section_method    equation
!!  
!!      array coefs_ctl
!!        coefs_ctl  x2     1.0
!!        coefs_ctl  y2     1.0
!!        coefs_ctl  z2     0.0
!!        coefs_ctl  xy     0.0
!!        coefs_ctl  yz     0.0
!!        coefs_ctl  zx     0.0
!!        coefs_ctl  x      0.0
!!        coefs_ctl  y      0.0
!!        coefs_ctl  z      0.0
!!        coefs_ctl  const  1.0
!!      end array coefs_ctl
!!  
!!      array section_area_ctl
!!        section_area_ctl   outer_core
!!      end array section_area_ctl
!!    end surface_define
!!  
!!    begin output_field_define
!!      array  output_field
!!        output_field    velocity         vector
!!        output_field    magnetic_field   radial
!!      end  array output_field
!!    end output_field_define
!!  end  cross_section_ctl
!! =======================================================
!!@endverbatim
!
      module ctl_data_pvr_sect_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_ctl_data_pvr_section
!
      implicit  none
!
      private :: read_ctl_file_sectioning_c
      private :: read_ctl_data_sectioning_c
!
      private :: set_pvr_section_ctl_flag_c
      private :: exit_pvr_section_ctl_flag_c
      private :: read_pvr_section_ctl_c
      private :: write_pvr_section_ctl_c
      private :: init_pvr_section_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_pvr_section_ctl(icount, id_ctl, hd_block,     &
     &                                 file_name, pvr_sect_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout), target :: file_name
      type(pvr_section_ctl), intent(inout), target :: pvr_sect_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(icount, id_ctl,                    &
     &                               hd_block, file_name,               &
     &                               c_loc(pvr_sect_ctl), c_buf,        &
     &                               read_ctl_file_sectioning_c,        &
     &                               read_ctl_data_sectioning_c)
!
      end subroutine sel_read_pvr_section_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_pvr_section_ctl(icount, id_ctl, hd_block,    &
     &                                 file_name, pvr_sect_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(pvr_section_ctl), intent(in), target :: pvr_sect_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_write_control_block(icount, id_ctl,                   &
     &                                hd_block, file_name,              &
     &                                c_loc(pvr_sect_ctl), c_buf,       &
     &                                write_pvr_section_ctl_c,          &
     &                                exit_pvr_section_ctl_flag_c)
!
      end subroutine sel_write_pvr_section_ctl
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_sectioning_c(hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      call read_control_file(hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_data_sectioning_c,                &
     &                       init_pvr_section_ctl_label_c,              &
     &                       exit_pvr_section_ctl_flag_c)
!
      end subroutine read_ctl_file_sectioning_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_sectioning_c(id_ctl, hd_block,           &
     &                                      blk_ptr, c_buf)
!
      use control_block_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_control_block_loop(id_ctl, hd_block, blk_ptr, c_buf,    &
     &                             read_pvr_section_ctl_c,              &
     &                             set_pvr_section_ctl_flag_c,          &
     &                             exit_pvr_section_ctl_flag_c)
!
      end subroutine read_ctl_data_sectioning_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_file_pvr_sectioning(id_ctl, file_name,       &
     &                                         pvr_sect_ctl)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: file_name
      type(pvr_section_ctl), intent(in), target :: pvr_sect_ctl
!
      type(buffer_for_control) :: new_cbuf
!
      call init_buffer_for_control(id_ctl, file_name, izero, new_cbuf)
      call write_control_file(c_loc(pvr_sect_ctl), new_cbuf,            &
     &                        write_pvr_section_ctl_c)
!
      end subroutine write_ctl_file_pvr_sectioning
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_pvr_section_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(pvr_section_ctl), pointer :: pvr_sect_ctl
!
      call c_f_pointer(blk_ptr, pvr_sect_ctl)
      pvr_sect_ctl%flag_pvr_sect_ctl = flag
!
      end subroutine set_pvr_section_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_pvr_section_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(pvr_section_ctl), pointer :: pvr_sect_ctl
!
      call c_f_pointer(blk_ptr, pvr_sect_ctl)
      exit_pvr_section_ctl_flag_c = pvr_sect_ctl%flag_pvr_sect_ctl
!
      end function exit_pvr_section_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_pvr_section_ctl_c(id_ctl, blk_ptr, c_buf)
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_section_ctl), pointer :: pvr_sect_ctl
!
      call c_f_pointer(blk_ptr, pvr_sect_ctl)
      call read_pvr_section_ctl_items(id_ctl, pvr_sect_ctl, c_buf)
!
      end subroutine read_pvr_section_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_pvr_section_ctl_c(id_ctl, blk_ptr, c_buf)
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_section_ctl), pointer :: pvr_sect_ctl
!
      call c_f_pointer(blk_ptr, pvr_sect_ctl)
      call write_pvr_section_ctl(id_ctl, pvr_sect_ctl, c_buf)
!
      end subroutine write_pvr_section_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_pvr_section_ctl_label_c(hd_block, blk_ptr)
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(pvr_section_ctl), pointer :: pvr_sect_ctl
!
      call c_f_pointer(blk_ptr, pvr_sect_ctl)
      call init_pvr_section_ctl_label(hd_block, pvr_sect_ctl)
!
      end subroutine init_pvr_section_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_pvr_sect_IO_wrap
