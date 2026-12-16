!>@file   ctl_data_view_trans_IO_wrap.f90
!!        module ctl_data_view_trans_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control block IO for repartition for visuzlization
!!
!!@verbatim
!!      subroutine sel_read_ctl_view_transfer(icount, id_ctl, hd_block, &
!!     &                                      file_name, mat_c, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(modeview_ctl), intent(inout), target :: mat_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_ctl_view_transfer(icount, id_ctl, hd_block,&
!!     &                                       file_name, mat_c, c_buf)
!!      subroutine write_ctl_file_view_transfer(id_ctl, file_name,      &
!!     &                                        mat_c)
!!        integer(kind = kint), intent(in) :: id_ctl
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(modeview_ctl), intent(inout), target :: mat_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!    example of control section
!!
!!  begin view_transform_ctl
!!
!!     begin image_size_ctl
!!       x_pixel_ctl  640
!!       y_pixel_ctl  480
!!     end image_size_ctl
!!
!!    array look_at_point_ctl
!!      look_at_point_ctl  x      3.0
!!      look_at_point_ctl  y     -8.0
!!      look_at_point_ctl  z      6.0 
!!    end  array look_at_point_ctl
!!
!!    array eye_position_ctl
!!      eye_position_ctl  x      3.0
!!      eye_position_ctl  y     -8.0
!!      eye_position_ctl  z      6.0
!!    end array eye_position_ctl
!!
!!    array up_direction_ctl
!!      up_direction_ctl  x      0.0
!!      up_direction_ctl  y      0.0
!!      up_direction_ctl  z      1.0
!!    end array up_direction_ctl
!!
!!    array view_rotation_vec_ctl
!!      view_rotation_vec_ctl  x      0.0
!!      view_rotation_vec_ctl  y      0.0
!!      view_rotation_vec_ctl  z      1.0
!!    end array view_rotation_vec_ctl
!!
!!    view_rotation_deg_ctl    60.0
!!
!!    scale_factor_ctl            1.0
!!    array scale_factor_vec_ctl
!!      scale_factor_vec_ctl  x      0.0
!!      scale_factor_vec_ctl  y      0.0
!!      scale_factor_vec_ctl  z      1.0
!!    end array scale_factor_vec_ctl
!!
!!    array eye_position_in_viewer_ctl
!!      eye_position_in_viewer_ctl  x      0.0
!!      eye_position_in_viewer_ctl  y      0.0
!!      eye_position_in_viewer_ctl  z      10.0
!!    end array eye_position_in_viewer_ctl
!!
!!    array  modelview_matrix_ctl
!!      modelview_matrix_ctl   1  1  1.0  end
!!      modelview_matrix_ctl   2  1  0.0  end
!!      modelview_matrix_ctl   3  1  0.0  end
!!      modelview_matrix_ctl   4  1  0.0  end
!!
!!      modelview_matrix_ctl   1  2  0.0  end
!!      modelview_matrix_ctl   2  2  1.0  end
!!      modelview_matrix_ctl   3  2  0.0  end
!!      modelview_matrix_ctl   4  2  0.0  end
!!
!!      modelview_matrix_ctl   1  3  0.0  end
!!      modelview_matrix_ctl   2  3  0.0  end
!!      modelview_matrix_ctl   3  3  1.0  end
!!      modelview_matrix_ctl   4  3  0.0  end
!!
!!      modelview_matrix_ctl   1  4  0.0  end
!!      modelview_matrix_ctl   2  4  0.0  end
!!      modelview_matrix_ctl   3  4  0.0  end
!!      modelview_matrix_ctl   4  4  1.0  end
!!    end array modelview_matrix_ctl
!!
!!    Orthogonal view....( perspective_near_ctl = perspective_far_ctl)
!!
!!    begin projection_matrix_ctl
!!      ...
!!    end projection_matrix_ctl
!!
!!    begin stereo_view_parameter_ctl
!!      focal_distance_ctl           40.0
!!      eye_separation_ctl            0.5
!!      eye_separation_angle          35.0
!!      eye_separation_step_by_angle     ON
!!    end stereo_view_parameter_ctl
!!
!!  end view_transform_ctl
!! =======================================================
!!@endverbatim
!
      module ctl_data_view_trans_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_ctl_data_4_view_transfer
!
      implicit  none
!
      private :: read_ctl_block_view_transfer_c
      private :: read_ctl_file_view_transfer_c
!
      private :: set_view_transfer_ctl_flag_c
      private :: exit_view_transfer_ctl_flag_c
      private :: read_ctl_view_transfer_item_c
      private :: write_view_transfer_ctl_c
      private :: init_view_trans_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_view_transfer(icount, id_ctl, hd_block,   &
     &                                      file_name, mat_c, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(modeview_ctl), intent(inout), target :: mat_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(icount, id_ctl, hd_block,          &
     &                               file_name, c_loc(mat_c), c_buf,    &
     &                               read_ctl_file_view_transfer_c,     &
     &                               read_ctl_block_view_transfer_c)
!
      end subroutine sel_read_ctl_view_transfer
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_view_transfer(icount, id_ctl, hd_block,  &
     &                                       file_name, mat_c, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: icount
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(modeview_ctl), intent(in), target :: mat_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(icount, id_ctl, hd_block,          &
    &                                file_name, c_loc(mat_c), c_buf,    &
    &                                write_view_transfer_ctl_c,         &
    &                                exit_view_transfer_ctl_flag_c)
!
      end subroutine sel_write_ctl_view_transfer
!
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_file_view_transfer(id_ctl, file_name,        &
     &                                        mat_c)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: file_name
      type(modeview_ctl), intent(in), target :: mat_c
!
      type(buffer_for_control) :: new_cbuf
!
      call init_buffer_for_control(id_ctl, file_name, izero, new_cbuf)
      call write_control_file(c_loc(mat_c), new_cbuf,                   &
     &                        write_view_transfer_ctl_c)
!
      end subroutine write_ctl_file_view_transfer
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_view_transfer_c(id_ctl, file_name,       &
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
     &                       read_ctl_block_view_transfer_c,            &
     &                       init_view_trans_ctl_label_c,               &
     &                       exit_view_transfer_ctl_flag_c)
!
      end subroutine read_ctl_file_view_transfer_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_block_view_transfer_c(id_ctl, hd_block,       &
     &                                          blk_ptr, c_buf)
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
     &                             read_ctl_view_transfer_item_c,       &
     &                             set_view_transfer_ctl_flag_c,        &
     &                             exit_view_transfer_ctl_flag_c)
!
      end subroutine read_ctl_block_view_transfer_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_view_transfer_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(modeview_ctl), pointer :: mat_c
!
      call c_f_pointer(blk_ptr, mat_c)
      mat_c%flag_view_transform = flag
!
      end subroutine set_view_transfer_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_view_transfer_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(modeview_ctl), pointer :: mat_c
!
      call c_f_pointer(blk_ptr, mat_c)
      exit_view_transfer_ctl_flag_c = mat_c%flag_view_transform
!
      end function exit_view_transfer_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_view_transfer_item_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_view_transfer_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(modeview_ctl), pointer :: mat_c
!
      call c_f_pointer(blk_ptr, mat_c)
      call read_ctl_view_transfer_item(id_ctl, mat_c, c_buf)
!
      end subroutine read_ctl_view_transfer_item_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_view_transfer_ctl_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_view_transfer_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(modeview_ctl), pointer :: mat_c
!
      call c_f_pointer(blk_ptr, mat_c)
      call write_view_transfer_ctl(id_ctl, mat_c, c_buf%level)
!
      end subroutine write_view_transfer_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_view_trans_ctl_label_c(hd_block, blk_ptr)
!
      use ctl_data_view_transfer_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(modeview_ctl), pointer :: mat_c
!
      call c_f_pointer(blk_ptr, mat_c)
      call init_view_transfer_ctl_label(hd_block, mat_c)
!
      end subroutine init_view_trans_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_view_trans_IO_wrap
