!>@file   ctl_data_viz_repart_IO_wrap.f90
!!        module ctl_data_viz_repart_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control block IO for repartition for visuzlization
!!
!!@verbatim
!!      subroutine sel_read_ctl_file_repart(id_control, hd_block,       &
!!     &                                    file_name, viz_repart_c,    &
!!     &                                    c_buf, error_file)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(viz_repartition_ctl), intent(inout), target :: viz_repart_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!      subroutine read_ctl_file_viz_repartition(id_control, file_name, &
!!     &                                         hd_block, viz_repart_c,&
!!     &                                         c_buf)
!!      subroutine read_ctl_data_viz_repartition(id_control, hd_block,  &
!!     &                                         viz_repart_c, c_buf)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(viz_repartition_ctl), intent(inout) :: viz_repart_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine sel_write_ctl_file_repart(id_control, hd_block,      &
!!     &                                     file_name, viz_repart_c,   &
!!     &                                     c_buf)
!!      subroutine write_ctl_file_viz_repartition(id_control, file_name,&
!!     &                                          viz_repart_c)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(viz_repartition_ctl), intent(inout), target :: viz_repart_c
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
      module ctl_data_viz_repart_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_ctl_data_volume_repart
!
      implicit  none
!
      private :: set_viz_repart_ctl_flag_c
      private :: exit_viz_repart_ctl_flag_c
      private :: read_ctl_viz_repart_items_c
      private :: write_ctl_viz_repart_items_c
      private :: init_viz_repart_ctl_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_file_repart(id_control, hd_block,         &
     &                                    file_name, viz_repart_c,      &
     &                                    c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(viz_repartition_ctl), intent(inout), target :: viz_repart_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block_o(iminus, id_control,                &
     &                               hd_block, file_name,               &
     &                               c_loc(viz_repart_c), c_buf,        &
     &                               read_ctl_viz_repart_items_c,       &
     &                               init_viz_repart_ctl_c,             &
     &                               set_viz_repart_ctl_flag_c,         &
     &                               exit_viz_repart_ctl_flag_c)
!
      end subroutine sel_read_ctl_file_repart
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_viz_repartition(id_control, file_name,   &
     &                                         hd_block, viz_repart_c,  &
     &                                         c_buf)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
!
      type(viz_repartition_ctl), intent(inout), target :: viz_repart_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_file_o(id_control, file_name,                     &
     &                       hd_block, c_loc(viz_repart_c), c_buf,      &
     &                       read_ctl_viz_repart_items_c,               &
     &                       init_viz_repart_ctl_c,                     &
     &                       set_viz_repart_ctl_flag_c,                 &
     &                       exit_viz_repart_ctl_flag_c)
!
      end subroutine read_ctl_file_viz_repartition
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_data_viz_repartition(id_control, hd_block,    &
     &                                         viz_repart_c, c_buf)
!
      use control_block_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(viz_repartition_ctl), intent(inout), target :: viz_repart_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(id_control, hd_block,                &
     &                             c_loc(viz_repart_c), c_buf,          &
     &                             read_ctl_viz_repart_items_c,         &
     &                             set_viz_repart_ctl_flag_c,           &
     &                             exit_viz_repart_ctl_flag_c)
!
      end subroutine read_ctl_data_viz_repartition
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_file_repart(id_control, hd_block,        &
     &                                     file_name, viz_repart_c,     &
     &                                     c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(viz_repartition_ctl), intent(in), target :: viz_repart_c
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(iminus, id_control, hd_block,      &
    &                            file_name, c_loc(viz_repart_c), c_buf, &
    &                            write_ctl_viz_repart_items_c,          &
    &                            exit_viz_repart_ctl_flag_c)
!
      end subroutine sel_write_ctl_file_repart
!
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_file_viz_repartition(id_control, file_name,  &
     &                                          viz_repart_c)
!
      use control_file_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
      type(viz_repartition_ctl), intent(in), target :: viz_repart_c
!
!
      call write_control_file(id_control, file_name,                    &
     &    c_loc(viz_repart_c), write_ctl_viz_repart_items_c)
!
      end subroutine write_ctl_file_viz_repartition
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_viz_repart_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(viz_repartition_ctl), pointer :: viz_repart_c
!
      call c_f_pointer(blk_ptr, viz_repart_c)
      viz_repart_c%flag_viz_repartition_ctl = flag
!
      end subroutine set_viz_repart_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_viz_repart_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(viz_repartition_ctl), pointer :: viz_repart_c
!
      call c_f_pointer(blk_ptr, viz_repart_c)
      exit_viz_repart_ctl_flag_c                                        &
     &    = viz_repart_c%flag_viz_repartition_ctl
!
      end function exit_viz_repart_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_viz_repart_items_c(id_control,                &
     &                                       blk_ptr, c_buf)
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(viz_repartition_ctl), pointer :: viz_repart_c
!
      call c_f_pointer(blk_ptr, viz_repart_c)
      call read_control_vol_repart_item(id_control,                     &
     &                                  viz_repart_c, c_buf)
!
      end subroutine read_ctl_viz_repart_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_viz_repart_items_c(id_control,               &
     &                                        blk_ptr, c_buf)
!
      integer(kind = kint), intent(in) :: id_control
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(viz_repartition_ctl), pointer :: viz_repart_c
!
      call c_f_pointer(blk_ptr, viz_repart_c)
      call write_control_vol_repart(id_control,                         &
     &                              viz_repart_c, c_buf%level)
!
      end subroutine write_ctl_viz_repart_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_viz_repart_ctl_c(hd_block, blk_ptr)
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(viz_repartition_ctl), pointer :: viz_repart_c
!
      call c_f_pointer(blk_ptr, viz_repart_c)
      call init_control_vol_repart_label(hd_block, viz_repart_c)
!
      end subroutine init_viz_repart_ctl_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_viz_repart_IO_wrap
