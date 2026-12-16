!>@file   ctl_data_LIC_noise_IO_wrap.f90
!!        module ctl_data_LIC_noise_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control data for resolutions of spherical shell
!!
!!@verbatim
!!      subroutine sel_read_ctl_block_lic_noise(id_control, hd_block,   &
!!     &                                    file_name, noise_ctl, c_buf)
!!      subroutine read_ctl_file_lic_noise(id_control, file_name,       &
!!     &                                   hd_block, noise_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(cube_noise_ctl), intent(inout), target :: noise_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine sel_write_ctl_block_lic_noise(id_control, hd_block,  &
!!     &                                         file_name, noise_ctl,  &
!!     &                                         c_buf)
!!      subroutine write_ctl_file_lic_noise(id_control, file_name,      &
!!     &                                    noise_ctl)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(cube_noise_ctl), intent(inout), target :: noise_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!    example of control section
!!
!!      List of flags  (Not used currently)
!!    noise_type:             'external_file' or 'random'
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!  begin cube_noise_ctl
!!    noise_type             'external_file'
!!    noise_file_prefix      'noise/noise_64'
!!    noise_file_format      'gzip'
!!
!!    noise_resolution          256
!!    noise_step_size            20
!!
!!    noise_cube_size          0.4
!!    noise_delta_x            0.01
!!  end cube_noise_ctl
!!
!! =======================================================
!!@endverbatim
!
      module ctl_data_LIC_noise_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_control_data_LIC_noise
!
      implicit  none
!
      private :: read_ctl_file_lic_noise_c
      private :: read_ctl_block_lic_noise_c
!
      private :: set_lic_noise_ctl_flag_c
      private :: exit_lic_noise_ctl_flag_c
      private :: read_lic_noise_control_items_c
      private :: write_lic_noise_control_data_c
      private :: init_lic_noise_control_label_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_block_lic_noise(id_control, hd_block,     &
     &                                    file_name, noise_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(cube_noise_ctl), intent(inout), target :: noise_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(iminus, id_control, hd_block,      &
     &                              file_name, c_loc(noise_ctl), c_buf, &
     &                              read_ctl_file_lic_noise_c,          &
     &                              read_ctl_block_lic_noise_c)
!
      end subroutine sel_read_ctl_block_lic_noise
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_lic_noise(id_control, file_name,         &
     &                                   hd_block, noise_ctl, c_buf)
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(cube_noise_ctl), intent(inout), target :: noise_ctl
!
!
      call read_ctl_file_lic_noise_c(id_control, file_name,             &
     &                               hd_block, c_loc(noise_ctl), c_buf)
!
      end subroutine read_ctl_file_lic_noise
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_block_lic_noise(id_control, hd_block,    &
     &                                         file_name, noise_ctl,    &
     &                                         c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(cube_noise_ctl), intent(in), target :: noise_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(iminus, id_control, hd_block,      &
    &                               file_name, c_loc(noise_ctl), c_buf, &
    &                               write_lic_noise_control_data_c,     &
    &                               exit_lic_noise_ctl_flag_c)
!
      end subroutine sel_write_ctl_block_lic_noise
!
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_file_lic_noise(id_control, file_name,        &
     &                                    noise_ctl)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
      type(cube_noise_ctl), intent(in), target :: noise_ctl
!
      type(buffer_for_control) :: new_cbuf
!
      call init_buffer_for_control(id_control, file_name, izero, new_cbuf)
      call write_control_file(c_loc(noise_ctl), new_cbuf,               &
     &                        write_lic_noise_control_data_c)
!
      end subroutine write_ctl_file_lic_noise
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_lic_noise_c(id_control, file_name,       &
     &                                     hd_block, blk_ptr, c_buf)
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
!
      call read_control_file(id_control, file_name,                     &
     &                       hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_block_lic_noise_c,                &
     &                       init_lic_noise_control_label_c,            &
     &                       exit_lic_noise_ctl_flag_c)
!
      end subroutine read_ctl_file_lic_noise_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_block_lic_noise_c(id_control, hd_block,       &
     &                                      blk_ptr, c_buf)
!
      use control_block_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_control_block_loop(id_control, hd_block,                &
     &                             blk_ptr, c_buf,                      &
     &                             read_lic_noise_control_items_c,      &
     &                             set_lic_noise_ctl_flag_c,            &
     &                             exit_lic_noise_ctl_flag_c)
!
      end subroutine read_ctl_block_lic_noise_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_lic_noise_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(cube_noise_ctl), pointer :: noise_ctl
!
      call c_f_pointer(blk_ptr, noise_ctl)
      noise_ctl%flag_cube_noise_ctl = flag
!
      end subroutine set_lic_noise_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_lic_noise_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(cube_noise_ctl), pointer :: noise_ctl
!
      call c_f_pointer(blk_ptr, noise_ctl)
      exit_lic_noise_ctl_flag_c = noise_ctl%flag_cube_noise_ctl
!
      end function exit_lic_noise_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_lic_noise_control_items_c(id_control,             &
     &                                          blk_ptr, c_buf)
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(cube_noise_ctl), pointer :: noise_ctl
!
      call c_f_pointer(blk_ptr, noise_ctl)
      call read_cube_noise_control_items(id_control, noise_ctl, c_buf)
!
      end subroutine read_lic_noise_control_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_lic_noise_control_data_c(id_control,             &
     &                                          blk_ptr, c_buf)
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(cube_noise_ctl), pointer :: noise_ctl
!
      call c_f_pointer(blk_ptr, noise_ctl)
      call write_cube_noise_control_data(id_control, noise_ctl,         &
     &                                   c_buf%level)
!
      end subroutine write_lic_noise_control_data_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_lic_noise_control_label_c(hd_block, blk_ptr)
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(cube_noise_ctl), pointer :: noise_ctl
!
      call c_f_pointer(blk_ptr, noise_ctl)
      call init_cube_noise_ctl_label(hd_block, noise_ctl)
!
      end subroutine init_lic_noise_control_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_LIC_noise_IO_wrap
