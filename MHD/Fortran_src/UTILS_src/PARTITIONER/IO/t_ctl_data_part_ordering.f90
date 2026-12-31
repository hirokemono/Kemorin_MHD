!>@file   t_ctl_data_part_ordering.f90
!!@brief  module t_ctl_data_part_ordering
!!
!!@author H. Matsui
!!@date Programmed in Sep., 2007
!
!>@brief  Control data for partitioner
!!
!!@verbatim
!!      subroutine dealloc_ctl_data_4_ele_ordeirng(p_order_c)
!!      subroutine init_ctl_data_4_ele_ordeirng(hd_block, p_order_c)
!!      subroutine read_ctl_data_4_ele_ordeirng(hd_block,               &
!!     &                                        p_order_c, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(part_ordering_control), intent(inout) :: p_order_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
!
      module t_ctl_data_part_ordering
!
      use m_precision
!
      use t_read_control_elements
      use t_control_array_character
      use skip_comment_f
!
      implicit    none
!
      type part_ordering_control
        character(len = kchara) :: block_name
!>        Structure for element group list for ordering
!!@n        ele_grp_ordering_ctl%c_tbl:  list of element group
        type(ctl_array_chara) :: ele_grp_ordering_ctl
!
        logical :: flag_ele_ordering_ctl = .FALSE.
      end type part_ordering_control
!
      character(len=kchara), parameter, private                         &
     &         :: hd_nele_grp_ordering  = 'ordering_ele_grp_ctl'
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine dealloc_ctl_data_4_ele_ordeirng(p_order_c)
!
      type(part_ordering_control), intent(inout) :: p_order_c
!
!
      call dealloc_control_array_chara(p_order_c%ele_grp_ordering_ctl)
!
      p_order_c%flag_ele_ordering_ctl = .FALSE.
!
      end subroutine dealloc_ctl_data_4_ele_ordeirng
!
! -----------------------------------------------------------------------
!
      subroutine init_ctl_data_4_ele_ordeirng(hd_block, p_order_c)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(part_ordering_control), intent(inout) :: p_order_c
!
!
      p_order_c%block_name = hd_block
      call init_chara_ctl_array_label(hd_nele_grp_ordering,             &
     &                                p_order_c%ele_grp_ordering_ctl)
!
      end subroutine init_ctl_data_4_ele_ordeirng
!
! -----------------------------------------------------------------------!
      subroutine read_ctl_data_4_ele_ordeirng(hd_block,                 &
     &                                        p_order_c, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(part_ordering_control), intent(inout) :: p_order_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(p_order_c%flag_ele_ordering_ctl) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_array_c1(c_buf%id_file, hd_nele_grp_ordering, &
     &                            p_order_c%ele_grp_ordering_ctl, c_buf)
      end do
      p_order_c%flag_ele_ordering_ctl = .TRUE.
!
      end subroutine read_ctl_data_4_ele_ordeirng
!
! -----------------------------------------------------------------------!
      end module t_ctl_data_part_ordering
