!>@file   t_ctl_data_part_ghost.f90
!!@brief  module t_ctl_data_part_ghost
!!
!!@author H. Matsui
!!@date Programmed in Sep., 2007
!
!>@brief  Control data for partitioner
!!
!!@verbatim
!!      subroutine reset_ctl_data_4_part_ghost(ghost_ctl)
!!      subroutine init_ctl_data_4_part_ghost(hd_block, ghost_ctl)
!!      subroutine read_ctl_data_4_part_ghost(hd_block,                 &
!!     &                                      ghost_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(control_data_part_ghost), intent(inout) :: ghost_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
!
      module t_ctl_data_part_ghost
!
      use m_precision
!
      use t_read_control_elements
      use t_ctl_data_4_platforms
      use t_ctl_data_4_FEM_mesh
      use t_ctl_data_FEM_sleeve_size
      use t_control_array_integer
      use t_control_array_character
      use t_control_array_charaint
      use t_ctl_data_part_ordering
      use skip_comment_f
!
      implicit    none
!
!
      type control_data_part_ghost
        character(len = kchara) :: block_name
!>        Flag for new patitioning method
        type(read_character_item) :: new_part_method_ctl
!>        Flag for selective ghost cells generation overlapping
        type(read_character_item) :: selective_ghost_ctl
!
        logical:: flag_part_ghost_ctl = .FALSE.
      end type control_data_part_ghost
!
      character(len=kchara), parameter, private                         &
     &         :: hd_new_partition =   'new_partition_ctl'
      character(len=kchara), parameter, private                         &
     &         :: hd_selective_ghost = 'selective_ghost_cell'
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine reset_ctl_data_4_part_ghost(ghost_ctl)
!
      type(control_data_part_ghost), intent(inout) :: ghost_ctl
!
!
      ghost_ctl%new_part_method_ctl%iflag = 0
      ghost_ctl%selective_ghost_ctl%iflag = 0
!
      ghost_ctl%flag_part_ghost_ctl = .FALSE.
!
      end subroutine reset_ctl_data_4_part_ghost
!
! -----------------------------------------------------------------------
!
      subroutine init_ctl_data_4_part_ghost(hd_block, ghost_ctl)
!
      character(len=kchara), intent(in) :: hd_block
      type(control_data_part_ghost), intent(inout) :: ghost_ctl
!
!
      ghost_ctl%block_name = hd_block
      call init_chara_ctl_item_label(hd_new_partition,                  &
     &                               ghost_ctl%new_part_method_ctl)
      call init_chara_ctl_item_label(hd_selective_ghost,                &
     &                               ghost_ctl%selective_ghost_ctl)
!
      end subroutine init_ctl_data_4_part_ghost
!
! -----------------------------------------------------------------------
!
      subroutine read_ctl_data_4_part_ghost(hd_block,                   &
     &                                      ghost_ctl, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(control_data_part_ghost), intent(inout) :: ghost_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(ghost_ctl%flag_part_ghost_ctl) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_chara_ctl_type                                        &
     &     (c_buf, hd_new_partition, ghost_ctl%new_part_method_ctl)
        call read_chara_ctl_type                                        &
     &     (c_buf, hd_selective_ghost, ghost_ctl%selective_ghost_ctl)
      end do
      ghost_ctl%flag_part_ghost_ctl = .TRUE.
!
      end subroutine read_ctl_data_4_part_ghost
!
! -----------------------------------------------------------------------
!
      end module t_ctl_data_part_ghost

