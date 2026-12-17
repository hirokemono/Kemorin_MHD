!>@file   ctl_data_LIC_param_IO_wrap.f90
!!        module ctl_data_LIC_param_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control block IO for map rendering 
!!
!!@verbatim
!!      subroutine sel_read_ctl_block_lic_params(id_ctl, hd_block,      &
!!     &                                       file_name, lic_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(lic_parameter_ctl), intent(inout), target :: lic_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_ctl_block_lic_params(id_ctl, hd_block,     &
!!     &                                      file_name, lic_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(lic_parameter_ctl), intent(inout), target :: lic_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!
!!  begin LIC_ctl
!!    elapsed_time_monitor    On
!!
!!    LIC_field           magnetic_field
!!
!!    color_field         magnetic_field
!!    color_component     amplitude
!!
!!!    opacity_field       magnetic_field
!!!    opacity_component   amplitude
!!
!!    begin LIC_repartition_ctl
!!     ...
!!    end LIC_repartition_ctl
!!
!!    array masking_control    1
!!      begin masking_control
!!        masking_field        magnetic_field
!!        masking_component    magnetic_field
!!        array masking_range      1
!!          masking_range       0.5    0.8
!!          ...
!!        end array masking_range
!!      end masking_control
!!      ...
!!    end array masking_control
!!
!!    begin cube_noise_ctl
!!      ...
!!    end cube_noise_ctl
!!
!!    begin kernel_ctl
!!      ...
!!    end kernel_ctl
!!
!!    vr_sample_mode         'fixed_size'
!!    step_size              0.005
!!
!!    normalization_type     'set_by_control'
!!    normalization_value     20.0
!!  end LIC_ctl
!!
!! =======================================================
!!@endverbatim
!
      module ctl_data_LIC_param_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_control_data_LIC
!
      implicit  none
!
      private :: read_ctl_file_lic_params_c
      private :: read_lic_control_data_c
!
      private :: set_lic_ctl_flag_c
      private :: exit_lic_ctl_flag_c
      private :: read_lic_control_data_items_c
      private :: write_lic_control_data_c
      private :: init_lic_control_label_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_block_lic_params(id_ctl, hd_block,        &
     &                                       file_name, lic_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(lic_parameter_ctl), intent(inout), target :: lic_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(iminus, id_ctl, hd_block,          &
     &                              file_name, c_loc(lic_ctl), c_buf,   &
     &                              read_ctl_file_lic_params_c,         &
     &                              read_lic_control_data_c)
!
      end subroutine sel_read_ctl_block_lic_params
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_block_lic_params(id_ctl, hd_block,       &
     &                                      file_name, lic_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(lic_parameter_ctl), intent(in), target :: lic_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(iminus, id_ctl, hd_block,          &
    &                               file_name, c_loc(lic_ctl), c_buf,   &
    &                               write_lic_control_data_c,           &
    &                               exit_lic_ctl_flag_c)
!
      end subroutine sel_write_ctl_block_lic_params
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_lic_params_c(hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(c_ptr) :: blk_ptr
!
      call read_control_file(hd_block, blk_ptr, c_buf,                  &
     &                       read_lic_control_data_c,                   &
     &                       init_lic_control_label_c,                  &
     &                       exit_lic_ctl_flag_c)
!
      end subroutine read_ctl_file_lic_params_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_lic_control_data_c(id_ctl, hd_block,              &
     &                                       blk_ptr, c_buf)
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
     &                             read_lic_control_data_items_c,       &
     &                             set_lic_ctl_flag_c,                  &
     &                             exit_lic_ctl_flag_c)
!
      end subroutine read_lic_control_data_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_lic_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(lic_parameter_ctl), pointer :: lic_ctl
!
      call c_f_pointer(blk_ptr, lic_ctl)
      lic_ctl%flag_lic_ctl = flag
!
      end subroutine set_lic_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_lic_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(lic_parameter_ctl), pointer :: lic_ctl
!
      call c_f_pointer(blk_ptr, lic_ctl)
      exit_lic_ctl_flag_c = lic_ctl%flag_lic_ctl
!
      end function exit_lic_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_lic_control_data_items_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_each_pvr_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(lic_parameter_ctl), pointer :: lic_ctl
!
      call c_f_pointer(blk_ptr, lic_ctl)
      call read_lic_control_data_items(id_ctl, lic_ctl, c_buf)
!
      end subroutine read_lic_control_data_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_lic_control_data_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_each_pvr_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(lic_parameter_ctl), pointer :: lic_ctl
!
      call c_f_pointer(blk_ptr, lic_ctl)
      call write_lic_control_data(id_ctl, lic_ctl, c_buf)
!
      end subroutine write_lic_control_data_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_lic_control_label_c(hd_block, blk_ptr)
!
      use ctl_data_each_pvr_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(lic_parameter_ctl), pointer :: lic_ctl
!
      call c_f_pointer(blk_ptr, lic_ctl)
      call init_lic_control_label(hd_block, lic_ctl)
!
      end subroutine init_lic_control_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_LIC_param_IO_wrap
