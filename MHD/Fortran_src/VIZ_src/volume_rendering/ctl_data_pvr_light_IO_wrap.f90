!>@file   ctl_data_pvr_light_IO_wrap.f90
!!        module ctl_data_pvr_light_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control block IO for light parameter for PVR
!!
!!@verbatim
!!      subroutine sel_read_ctl_file_pvr_light(id_control, hd_block,    &
!!     &                                       file_name, light,        &
!!     &                                       c_buf, error_file)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(pvr_light_ctl), intent(inout), target :: light
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_ctl_file_pvr_light(id_control, hd_block,   &
!!     &                                        file_name, light, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(pvr_light_ctl), intent(inout), target :: light
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!    example of control section
!!
!!  begin lighting_ctl
!!    array position_of_lights
!!      position_of_lights    0.0   0.0    0.0   end
!!      position_of_lights  -10.0   0.0  -10.0   end
!!      position_of_lights  -10.0   0.0    0.0   end
!!      position_of_lights    0.0  10.0    0.0   end
!!    end array position_of_lights
!!!
!!    ambient_coef_ctl              0.5
!!    diffuse_coef_ctl              5.6
!!    specular_coef_ctl             0.8
!!  end lighting_ctl
!!
!! =======================================================
!!@endverbatim
!
      module ctl_data_pvr_light_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_ctl_data_pvr_light
!
      implicit  none
!
      private :: read_ctl_file_pvr_light_c
      private :: read_ctl_data_pvr_light_c
!
      private :: set_pvr_light_ctl_flag_c
      private :: exit_pvr_light_ctl_flag_c
      private :: read_ctl_pvr_light_items_c
      private :: write_ctl_data_pvr_light_c
      private :: init_shell_pvr_light_ctl_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_file_pvr_light(id_control, hd_block,      &
     &                                       file_name, light, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(pvr_light_ctl), intent(inout), target :: light
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block2(iminus, id_control, hd_block,     &
     &                               file_name, c_loc(light), c_buf,    &
     &                               read_ctl_file_pvr_light_c,         &
     &                               read_ctl_data_pvr_light_c)
!      call select_read_control_block_o(iminus, id_control, hd_block,     &
!     &                               file_name, c_loc(light), c_buf,   &
!     &                               read_ctl_pvr_light_items_c,       &
!     &                               init_shell_pvr_light_ctl_c,       &
!     &                               set_pvr_light_ctl_flag_c,         &
!     &                               exit_pvr_light_ctl_flag_c)
!
      end subroutine sel_read_ctl_file_pvr_light
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_file_pvr_light(id_control, hd_block,     &
     &                                        file_name, light, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(pvr_light_ctl), intent(in), target :: light
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(iminus, id_control, hd_block,      &
    &                                file_name, c_loc(light), c_buf,    &
    &                                write_ctl_data_pvr_light_c,        &
    &                                exit_pvr_light_ctl_flag_c)
!
      end subroutine sel_write_ctl_file_pvr_light
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_pvr_light_c(id_control, file_name,       &
     &                                      hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(c_ptr) :: blk_ptr
!
      call read_control_file2(id_control, file_name,                    &
     &                       hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_data_pvr_light_c,                 &
     &                       init_shell_pvr_light_ctl_c,                &
     &                       exit_pvr_light_ctl_flag_c)
!
      end subroutine read_ctl_file_pvr_light_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_pvr_light_c(id_ctl, hd_block,            &
     &                                     blk_ptr, c_buf)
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
     &                             read_ctl_pvr_light_items_c,          &
     &                             set_pvr_light_ctl_flag_c,            &
     &                             exit_pvr_light_ctl_flag_c)
!
      end subroutine read_ctl_data_pvr_light_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_pvr_light_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(pvr_light_ctl), pointer :: light
!
      call c_f_pointer(blk_ptr, light)
      light%flag_pvr_lighting = flag
!
      end subroutine set_pvr_light_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_pvr_light_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(pvr_light_ctl), pointer :: light
!
      call c_f_pointer(blk_ptr, light)
      exit_pvr_light_ctl_flag_c = light%flag_pvr_lighting
!
      end function exit_pvr_light_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_pvr_light_items_c(id_control, blk_ptr, c_buf)
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_light_ctl), pointer :: light
!
      call c_f_pointer(blk_ptr, light)
      call read_lighting_ctl_items(id_control, light, c_buf)
!
      end subroutine read_ctl_pvr_light_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_data_pvr_light_c(id_control,                 &
     &                                      blk_ptr, c_buf)
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(pvr_light_ctl), pointer :: light
!
      call c_f_pointer(blk_ptr, light)
      call write_lighting_ctl(id_control, light, c_buf%level)
!
      end subroutine write_ctl_data_pvr_light_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_shell_pvr_light_ctl_c(hd_block, blk_ptr)
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(pvr_light_ctl), pointer :: light
!
      call c_f_pointer(blk_ptr, light)
      call init_lighting_ctl_label(hd_block, light)
!
      end subroutine init_shell_pvr_light_ctl_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_pvr_light_IO_wrap
