!>@file   ctl_block_volume_grping_IO.f90
!!        module ctl_block_volume_grping_IO
!!
!!@author H. Matsui
!!@date Programmed in Sep., 2006
!!@n    Modified in Nov., 2006
!!
!> @brief Control input routine for volume grouping
!!
!!@verbatim
!!      subroutine read_ctl_data_new_partition(hd_block,                &
!!     &                                       new_part_c, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(new_patition_control), intent(inout), target             &
!!     &                                         :: new_part_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_ctl_data_new_partition(new_part_ctl, c_buf)
!!        type(new_patition_control), intent(in) :: new_part_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!! ------------------------------------------------------------------
!!    Example of control block
!!
!!    begin new_partitioning_ctl
!!      repartition_table_prefix      'mesh_new/transfer_table'
!!      repartition_table_format      'merged_bin_gz'
!!
!!      array dir_domain_ctl
!!        dir_domain_ctl  x     3
!!        dir_domain_ctl  y     4
!!        dir_domain_ctl  z     8
!!      end array dir_domain_ctl
!!      group_ratio_to_domain_ctl    100
!!
!!      sleeve_level_ctl             2
!!
!!!!      partition_reference_ctl:
!!!!         SAVED_COUNT, PREDICTED_COUNT, STACKED_COUNT, AVERAGE_COUNT
!!!!         VOLUME_BASED, NUMBER_BASED, or NO_REPARTITION
!!      partition_reference_ctl         VOLUME_BASED
!!
!!      trace_count_file_prefix         'line_integration_count'
!!      trace_count_file_format         'merged_bin_gz'
!!
!!      weight_to_previous          0.6
!!      power_of_volume_ctl         0.5
!!
!!      masking_switch_ctl          On
!!      masking_weight_ctl          0.1
!!      array masking_control
!!        begin masking_control
!!          masking_field        magnetic_field
!!          masking_component    amplitude
!!          array masking_range      1
!!            masking_range       0.5    0.8
!!            ...
!!          end array masking_range
!!        end masking_control
!!        ...
!!      end array masking_control
!!    end new_partitioning_ctl
!! ------------------------------------------------------------------
!!@endverbatim
!>@n
      module ctl_block_volume_grping_IO
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_volume_grouping
!
      implicit  none
!
      private :: read_ctl_new_partition_items_c
      private :: set_new_partition_ctl_flag_c
      private :: exit_new_partition_ctl_flag_c
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_ctl_data_new_partition(hd_block,                  &
     &                                       new_part_c, c_buf)
!
      use control_block_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(new_patition_control), intent(inout), target                 &
     &                                         :: new_part_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_block_loop(hd_block, c_loc(new_part_c), c_buf,  &
     &                             read_ctl_new_partition_items_c,      &
     &                             set_new_partition_ctl_flag_c,        &
     &                             exit_new_partition_ctl_flag_c)
!
      end subroutine read_ctl_data_new_partition
!
!  ---------------------------------------------------------------------
!
      subroutine write_ctl_data_new_partition(new_part_c, c_buf)
!
      use write_control_elements
      use ctl_data_volume_grouping_IO
!
      type(new_patition_control), intent(in) :: new_part_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: maxlen = 0
!
!
      if(new_part_c%flag_new_patition_ctl .eqv. .FALSE.) return
!
      maxlen = max_label_len_vol_grouping_ctl(izero)
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       new_part_c%block_name)
      call write_ctl_new_partition_items(maxlen, new_part_c, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      new_part_c%block_name)
!
      end subroutine write_ctl_data_new_partition
!
! -----------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_new_partition_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(new_patition_control), pointer :: new_part_c
!
      call c_f_pointer(blk_ptr, new_part_c)
      new_part_c%flag_new_patition_ctl = flag
!
      end subroutine set_new_partition_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_new_partition_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(new_patition_control), pointer :: new_part_c
!
      call c_f_pointer(blk_ptr, new_part_c)
      exit_new_partition_ctl_flag_c = new_part_c%flag_new_patition_ctl
!
      end function exit_new_partition_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_new_partition_items_c(blk_ptr, c_buf)
!
      use ctl_data_volume_grouping_IO
!
      type(c_ptr) :: blk_ptr
      type(buffer_for_control), intent(inout)  :: c_buf
!
      type(new_patition_control), pointer :: new_part_c
!
      call c_f_pointer(blk_ptr, new_part_c)
      call read_ctl_new_partition_items(new_part_c, c_buf)
!
      end subroutine read_ctl_new_partition_items_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_block_volume_grping_IO
