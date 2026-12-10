!>@file   ctl_data_LIC_kernel_IO_wrap.f90
!!        module ctl_data_LIC_kernel_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control data for resolutions of spherical shell
!!
!!@verbatim
!!      subroutine sel_read_ctl_block_lic_kernel(id_control, hd_block,  &
!!     &                                         file_name, kernel_ctl, &
!!     &                                         c_buf, error_file)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(lic_kernel_ctl), intent(inout), target :: kernel_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!      subroutine read_ctl_file_lic_kernel(id_control, file_name,      &
!!     &                                    hd_block, kernel_ctl)
!!      subroutine read_ctl_block_lic_kernel(id_control, hd_block,      &
!!     &                                     kernel_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(lic_kernel_ctl), intent(inout) :: kernel_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine sel_write_ctl_block_lic_kernel(id_control, hd_block, &
!!     &                                          file_name, kernel_ctl,&
!!     &                                          c_buf)
!!      subroutine write_ctl_file_lic_kernel(id_control, file_name,     &
!!     &                                     kernel_ctl)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(lic_kernel_ctl), intent(inout), target :: kernel_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!    example of control section
!!
!!      List of flags  (Not used currently)
!!    kernel_type:             'gaussian' or 'triangle'
!!    trace_length_mode:       'length'  or  'element_count'
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!  begin kernel_ctl
!!    kernel_type            'Gaussian'
!!
!!    kernel_resolution          256
!!    peak_position_ctl          0.4
!!    gaussian_width_ctl         0.25
!!
!!    trace_length_mode   'length'
!!    half_length_ctl           0.3
!!    max_trace_count             8
!!  end kernel_ctl
!!
!! =======================================================
!!@endverbatim
!
      module ctl_data_LIC_kernel_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use t_control_data_LIC_kernel
!
      implicit  none
!
      private :: set_lic_kernel_ctl_flag_c
      private :: exit_lic_kernel_ctl_flag_c
      private :: read_kernel_control_items_c
      private :: write_kernel_control_data_c
      private :: init_kernel_control_label_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_block_lic_kernel(id_control, hd_block,    &
     &                                         file_name, kernel_ctl,   &
     &                                         c_buf, error_file)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(lic_kernel_ctl), intent(inout), target :: kernel_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      logical, intent(inout) :: error_file
!
!
      call select_read_control_block(id_control, hd_block, file_name,   &
     &                            c_loc(kernel_ctl), c_buf, error_file, &
     &                            read_kernel_control_items_c,          &
     &                            init_kernel_control_label_c,          &
     &                            set_lic_kernel_ctl_flag_c,            &
     &                            exit_lic_kernel_ctl_flag_c)
!
      end subroutine sel_read_ctl_block_lic_kernel
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_lic_kernel(id_control, file_name,        &
     &                                    hd_block, kernel_ctl)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
!
      type(lic_kernel_ctl), intent(inout), target :: kernel_ctl
!
!
      call read_control_file(id_control, file_name,                     &
     &                       hd_block, c_loc(kernel_ctl),               &
     &                       read_kernel_control_items_c,               &
     &                       init_kernel_control_label_c,               &
     &                       set_lic_kernel_ctl_flag_c,                 &
     &                       exit_lic_kernel_ctl_flag_c)
!
      end subroutine read_ctl_file_lic_kernel
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_block_lic_kernel(id_control, hd_block,        &
     &                                     kernel_ctl, c_buf)
!
      use control_block_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(lic_kernel_ctl), intent(inout), target :: kernel_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(id_control, hd_block,                &
     &                             c_loc(kernel_ctl), c_buf,            &
     &                             read_kernel_control_items_c,         &
     &                             set_lic_kernel_ctl_flag_c,           &
     &                             exit_lic_kernel_ctl_flag_c)
!
      end subroutine read_ctl_block_lic_kernel
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_block_lic_kernel(id_control, hd_block,   &
     &                                          file_name, kernel_ctl,  &
     &                                          c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(lic_kernel_ctl), intent(in), target :: kernel_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(id_control, hd_block, file_name,   &
    &                                c_loc(kernel_ctl), c_buf,          &
    &                                write_kernel_control_data_c)
!
      end subroutine sel_write_ctl_block_lic_kernel
!
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_file_lic_kernel(id_control, file_name,       &
     &                                     kernel_ctl)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
      type(lic_kernel_ctl), intent(in), target :: kernel_ctl
!
!
      call write_control_file(id_control, file_name, c_loc(kernel_ctl), &
     &                        write_kernel_control_data_c)
!
      end subroutine write_ctl_file_lic_kernel
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_lic_kernel_ctl_flag_c(flag, c_spctl)
!
      logical, intent(in) :: flag
      type(c_ptr) :: c_spctl
!
      type(lic_kernel_ctl), pointer :: kernel_ctl
!
      call c_f_pointer(c_spctl, kernel_ctl)
      kernel_ctl%flag_kernel_control = flag
!
      end subroutine set_lic_kernel_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_lic_kernel_ctl_flag_c(c_spctl)
!
      type(c_ptr) :: c_spctl
      type(lic_kernel_ctl), pointer :: kernel_ctl
!
      call c_f_pointer(c_spctl, kernel_ctl)
      exit_lic_kernel_ctl_flag_c = kernel_ctl%flag_kernel_control
!
      end function exit_lic_kernel_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_kernel_control_items_c(id_control,                &
     &                                      c_spctl, c_buf)
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: c_spctl
!
      type(lic_kernel_ctl), pointer :: kernel_ctl
!
      call c_f_pointer(c_spctl, kernel_ctl)
      call read_kernel_control_items(id_control, kernel_ctl, c_buf)
!
      end subroutine read_kernel_control_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_kernel_control_data_c(id_control,                &
     &                                       c_spctl, c_buf)
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: c_spctl
!
      type(lic_kernel_ctl), pointer :: kernel_ctl
!
      call c_f_pointer(c_spctl, kernel_ctl)
      call write_kernel_control_data(id_control, kernel_ctl, c_buf%level)
!
      end subroutine write_kernel_control_data_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_kernel_control_label_c(hd_block, c_spctl)
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: c_spctl
!
      type(lic_kernel_ctl), pointer :: kernel_ctl
!
      call c_f_pointer(c_spctl, kernel_ctl)
      call init_kernel_control_label(hd_block, kernel_ctl)
!
      end subroutine init_kernel_control_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_LIC_kernel_IO_wrap
