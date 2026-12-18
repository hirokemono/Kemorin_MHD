!>@file   ctl_block_dynamo_vizs_IO.f90
!!        module ctl_block_dynamo_vizs_IO
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control block IO for map rendering 
!!
!!@verbatim
!!      subroutine sel_read_ctl_block_dynamo_vizs(id_ctl, hd_block,     &
!!     &                                      file_name, zm_ctls, c_buf)
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(sph_dynamo_viz_controls), intent(inout), target :: zm_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_ctl_block_dynamo_vizs(id_ctl, hd_block,    &
!!     &                                      file_name, zm_ctls, c_buf)
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(sph_dynamo_viz_controls), intent(inout), target :: zm_ctls
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!! =======================================================
!!  begin dynamo_vizs_control
!!    begin crustal_filtering_ctl
!!      truncation_degree_ctl        13
!!    end crustal_filtering_ctl
!!
!!    file  zonal_mean_section_ctl
!!    begin  zonal_RMS_section_ctl
!!      ....
!!    end zonal_RMS_section_ctl
!!
!!    array zonal_mean_rendering_ctl
!!      file zonal_mean_rendering_ctl  ctl_zm_Bline
!!      begin  zonal_mean_rendering_ctl
!!        ....
!!      end    zonal_mean_rendering_ctl
!!    end array zonal_mean_rendering_ctl
!!
!!    array zonal_RMS_rendering_ctl
!!      file zonal_RMS_rendering_ctl  ctl_zRMS_Bline
!!      begin  zonal_RMS_rendering_ctl
!!        ....
!!      end    zonal_RMS_rendering_ctl
!!    end array zonal_RMS_rendering_ctl
!!  end dynamo_vizs_control
!!
!! =======================================================
!!@endverbatim
!
      module ctl_block_dynamo_vizs_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_control_data_dynamo_vizs
!
      implicit  none
!
      private :: read_ctl_file_dynamo_vizs_c
      private :: read_ctl_block_dynamo_vizs_c
!
      private :: set_zm_viz_ctl_flag_c
      private :: exit_zm_viz_ctl_flag_c
      private :: read_dynamo_viz_ctl_items_c
      private :: write_dynamo_viz_control_c
      private :: init_dynamo_viz_control_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_ctl_block_dynamo_vizs(id_ctl, hd_block,       &
     &                                      file_name, zm_ctls, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(sph_dynamo_viz_controls), intent(inout), target :: zm_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(iminus, id_ctl, hd_block,          &
     &                              file_name, c_loc(zm_ctls), c_buf,   &
     &                              read_ctl_file_dynamo_vizs_c,        &
     &                              read_ctl_block_dynamo_vizs_c)
!
      end subroutine sel_read_ctl_block_dynamo_vizs
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_ctl_block_dynamo_vizs(id_ctl, hd_block,      &
     &                                      file_name, zm_ctls, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(sph_dynamo_viz_controls), intent(in), target :: zm_ctls
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(iminus, id_ctl, hd_block,          &
    &                               file_name, c_loc(zm_ctls), c_buf,   &
    &                               write_dynamo_viz_control_c,         &
    &                               exit_zm_viz_ctl_flag_c)
!
      end subroutine sel_write_ctl_block_dynamo_vizs
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_each_pvr(hd_block, zm_ctls, c_buf)
!
      use control_file_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(sph_dynamo_viz_controls), intent(inout), target :: zm_ctls
      type(buffer_for_control), intent(inout) :: c_buf
!
      call read_ctl_file_dynamo_vizs_c(hd_block, c_loc(zm_ctls), c_buf)
!
      end subroutine read_ctl_file_each_pvr
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_dynamo_vizs_c(hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(c_ptr) :: blk_ptr
!
      call read_control_file(hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_block_dynamo_vizs_c,              &
     &                       init_dynamo_viz_control_c,                 &
     &                       exit_zm_viz_ctl_flag_c)
!
      end subroutine read_ctl_file_dynamo_vizs_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_block_dynamo_vizs_c(id_ctl, hd_block,         &
     &                                        blk_ptr, c_buf)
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
     &                             read_dynamo_viz_ctl_items_c,         &
     &                             set_zm_viz_ctl_flag_c,               &
     &                             exit_zm_viz_ctl_flag_c)
!
      end subroutine read_ctl_block_dynamo_vizs_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_zm_viz_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(sph_dynamo_viz_controls), pointer :: zm_ctls
!
      call c_f_pointer(blk_ptr, zm_ctls)
      zm_ctls%flag_zm_viz_ctl = flag
!
      end subroutine set_zm_viz_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_zm_viz_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(sph_dynamo_viz_controls), pointer :: zm_ctls
!
      call c_f_pointer(blk_ptr, zm_ctls)
      exit_zm_viz_ctl_flag_c = zm_ctls%flag_zm_viz_ctl
!
      end function exit_zm_viz_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_dynamo_viz_ctl_items_c(id_ctl, blk_ptr, c_buf)
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(sph_dynamo_viz_controls), pointer :: zm_ctls
!
      call c_f_pointer(blk_ptr, zm_ctls)
      call read_dynamo_viz_ctl_items(id_ctl, zm_ctls, c_buf)
!
      end subroutine read_dynamo_viz_ctl_items_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_dynamo_viz_control_c(id_ctl, blk_ptr, c_buf)
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(sph_dynamo_viz_controls), pointer :: zm_ctls
!
      call c_f_pointer(blk_ptr, zm_ctls)
      call write_dynamo_viz_control(id_ctl, zm_ctls, c_buf)
!
      end subroutine write_dynamo_viz_control_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_dynamo_viz_control_c(hd_block, blk_ptr)
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(sph_dynamo_viz_controls), pointer :: zm_ctls
!
      call c_f_pointer(blk_ptr, zm_ctls)
      call init_dynamo_viz_control(hd_block, zm_ctls)
!
      end subroutine init_dynamo_viz_control_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_block_dynamo_vizs_IO
