!>@file   ctl_data_pvr_color_IO_wrap.f90
!!        module ctl_data_pvr_color_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control block IO for map rendering 
!!
!!@verbatim
!!      subroutine sel_read_ctl_pvr_color_file(id_ctl, hd_block,        &
!!     &                                  file_name, cmap_cbar_c, c_buf)
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(pvr_colormap_bar_ctl), intent(inout), target             &
!!     &                                         :: cmap_cbar_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_ctl_pvr_color_file(id_ctl, hd_block,       &
!!     &                                        file_name, cmap_cbar_c, &
!!     &                                        c_buf)
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(pvr_colormap_bar_ctl), intent(in), target :: cmap_cbar_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!     example of control for Kemo's surface rendering
!!
!!  begin pvr_color_ctl   (BMP or PNG)
!!    begin colormap_ctl
!!      ...
!!    end   colormap_ctl
!!
!!    begin colorbar_ctl
!!      ...
!!    end colorbar_ctl
!!  end pvr_color_ctl
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!! =======================================================
!!@endverbatim
!
      module ctl_data_pvr_color_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_ctl_data_pvr_colormap_bar
!
      implicit  none
!
      private :: read_ctl_file_pvr_cmap_cbar_c
      private :: read_ctl_data_pvr_cmap_cbar_c
!
      private :: set_pvr_cmap_cbar_ctl_flag_c
      private :: exit_pvr_cmap_cbar_ctl_flag_c
      private :: read_pvr_cmap_cbar_ctl_items_c
      private :: write_pvr_colormap_bar_ctl_c
      private :: init_pvr_cmap_cbar_label_c
!
      character(len = kchara), parameter, private                       &
     &              :: hd_colormap_file =  "pvr_color_ctl"
!
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_pvr_color_file(id_ctl, hd_block,          &
     &                                  file_name, cmap_cbar_c, c_buf)
!
      use select_control_block_IO
      use ctl_data_pvr_colormap_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(pvr_colormap_bar_ctl), intent(inout), target                 &
     &                                         :: cmap_cbar_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(iminus, id_ctl, hd_block,          &
     &                            file_name, c_loc(cmap_cbar_c), c_buf, &
     &                            read_ctl_file_pvr_cmap_cbar_c,        &
     &                            read_ctl_data_pvr_cmap_cbar_c)
!
      if(cmap_cbar_c%flag_cmap_cbar) return
        file_name = 'NO_FILE'
        call read_pvr_cmap_cbar_items(id_ctl, cmap_cbar_c, c_buf)
!
        call read_pvr_colordef_ctl(id_ctl, hd_colormap_file,            &
     &                             cmap_cbar_c%color, c_buf)
!
      end subroutine sel_read_ctl_pvr_color_file
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_pvr_color_file(id_ctl, hd_block,         &
     &                                        file_name, cmap_cbar_c,   &
     &                                        c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(pvr_colormap_bar_ctl), intent(in), target :: cmap_cbar_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_write_control_block(iminus, id_ctl, hd_block,         &
     &                            file_name, c_loc(cmap_cbar_c), c_buf, &
     &                            write_pvr_colormap_bar_ctl_c,         &
     &                            exit_pvr_cmap_cbar_ctl_flag_c)
!
      if(cmap_cbar_c%flag_cmap_cbar) return
      call write_pvr_cmap_cbar_items(id_ctl, cmap_cbar_c, c_buf%level)
!
      end subroutine sel_write_ctl_pvr_color_file
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_pvr_cmap_cbar_c(id_ctl, file_name,       &
     &                                        hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_control_file(id_ctl, file_name,                         &
     &                       hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_data_pvr_cmap_cbar_c,             &
     &                       init_pvr_cmap_cbar_label_c,                &
     &                       exit_pvr_cmap_cbar_ctl_flag_c)
!
      end subroutine read_ctl_file_pvr_cmap_cbar_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_pvr_cmap_cbar_c(id_ctl, hd_block,        &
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
      call read_control_block_loop(id_ctl, hd_block,                    &
     &                             blk_ptr, c_buf,                      &
     &                             read_pvr_cmap_cbar_ctl_items_c,      &
     &                             set_pvr_cmap_cbar_ctl_flag_c,        &
     &                             exit_pvr_cmap_cbar_ctl_flag_c)
!
      call read_control_block_loop(id_ctl, hd_colormap_file,            &
     &                             blk_ptr, c_buf,                      &
     &                             read_pvr_cmap_cbar_ctl_items_c,      &
     &                             set_pvr_cmap_cbar_ctl_flag_c,        &
     &                             exit_pvr_cmap_cbar_ctl_flag_c)
!
      end subroutine read_ctl_data_pvr_cmap_cbar_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_pvr_cmap_cbar_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(pvr_colormap_bar_ctl), pointer :: cmap_cbar_c
!
      call c_f_pointer(blk_ptr, cmap_cbar_c)
      cmap_cbar_c%flag_cmap_cbar = flag
!
      end subroutine set_pvr_cmap_cbar_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_pvr_cmap_cbar_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(pvr_colormap_bar_ctl), pointer :: cmap_cbar_c
!
      call c_f_pointer(blk_ptr, cmap_cbar_c)
      exit_pvr_cmap_cbar_ctl_flag_c = cmap_cbar_c%flag_cmap_cbar
!
      end function exit_pvr_cmap_cbar_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_pvr_cmap_cbar_ctl_items_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_pvr_colormap_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_colormap_bar_ctl), pointer :: cmap_cbar_c
!
      call c_f_pointer(blk_ptr, cmap_cbar_c)
      call read_pvr_cmap_cbar_items(id_ctl, cmap_cbar_c, c_buf)
!
      end subroutine read_pvr_cmap_cbar_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_pvr_colormap_bar_ctl_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_pvr_colormap_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_colormap_bar_ctl), pointer :: cmap_cbar_c
!
      call c_f_pointer(blk_ptr, cmap_cbar_c)
      call write_pvr_cmap_cbar(id_ctl, cmap_cbar_c, c_buf)
!
      end subroutine write_pvr_colormap_bar_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_pvr_cmap_cbar_label_c(hd_block, blk_ptr)
!
      use ctl_data_pvr_colormap_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(pvr_colormap_bar_ctl), pointer :: cmap_cbar_c
!
      call c_f_pointer(blk_ptr, cmap_cbar_c)
      call init_pvr_cmap_cbar_label(hd_block, cmap_cbar_c)
!
      end subroutine init_pvr_cmap_cbar_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_pvr_color_IO_wrap
