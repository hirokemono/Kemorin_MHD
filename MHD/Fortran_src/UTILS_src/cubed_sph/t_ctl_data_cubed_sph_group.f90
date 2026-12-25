!>@file   t_ctl_data_cubed_sph_group.f90
!!        module t_ctl_data_cubed_sph_group
!!
!!@author H. Matsui
!!@date Programmed in Apr., 2006
!!
!>@brief  Control block for cubed sphere construction
!!
!!@verbatim
!!      subroutine dealloc_ctl_data_cubed_sph_grp(csph_grp_c)
!!        type(cubed_sph_group_ctl), intent(inout) :: csph_grp_c
!!
!!      subroutine init_ctl_node_bc_4_shell(hd_block, csph_grp_c)
!!      subroutine init_ctl_ele_bc_4_shell(hd_block, csph_grp_c)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(cubed_sph_group_ctl), intent(inout) :: csph_grp_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine read_ctl_node_bc_4_shell(hd_block, csph_grp_c, c_buf)
!!      subroutine read_ctl_ele_bc_4_shell(hd_block, csph_grp_c, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(cubed_sph_group_ctl), intent(inout) :: csph_grp_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine write_ctl_data_cubed_sph_group(csph_grp_c, c_buf)
!!        type(cubed_sph_group_ctl), intent(in) :: csph_grp_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
!
      module t_ctl_data_cubed_sph_group
!
      use m_precision
      use m_constants
!
      use skip_comment_f
      use t_read_control_elements
      use t_control_array_charaint
      use t_control_array_integer
!
      implicit none
!
!
!>       Structure for surface group
      type cubed_sph_group_ctl
        character(len = kchara) :: block_name = 'group_ctl'
!
!>       Structure for group name and stack
!!@n      group_name_ctl%num:    Number of element group
!!@n      group_name_ctl%c_tbl:  element group name
!!@n      group_name_ctl%ivec:   Stack for each element group
        type(ctl_array_ci) :: group_name_ctl
!>       Structure for group name and stack
!!@n      group_layer_ctl%num:  Number of total layers
!!                                for element group
!!@n      group_layer_ctl%ivec: List of radial layer
        type(ctl_array_int) :: group_layer_ctl
!
        logical :: flag_cubed_sph_grp_def = .FALSE.
      end type cubed_sph_group_ctl
!
!
      character(len=kchara), parameter, private                         &
     &             :: hd_num_nod_grp =   'nod_grp_name_ctl'
      character(len=kchara), parameter, private                         &
     &             :: hd_num_nod_layer = 'nod_layer_id_ctl'
!
      character(len=kchara), parameter, private                         &
     &             :: hd_num_ele_grp =   'ele_grp_name_ctl'
      character(len=kchara), parameter, private                         &
     &             :: hd_num_ele_layer = 'ele_layer_id_ctl'
!
!   --------------------------------------------------------------------
!
      contains
!
!   --------------------------------------------------------------------
!
      subroutine dealloc_ctl_data_cubed_sph_grp(csph_grp_c)
!
      type(cubed_sph_group_ctl), intent(inout) :: csph_grp_c
!
!
      call dealloc_control_array_c_i(csph_grp_c%group_name_ctl)
      call dealloc_control_array_int(csph_grp_c%group_layer_ctl)
!
      end subroutine dealloc_ctl_data_cubed_sph_grp
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine init_ctl_node_bc_4_shell(hd_block, csph_grp_c)
!
      character(len=kchara), intent(in) :: hd_block
      type(cubed_sph_group_ctl), intent(inout) :: csph_grp_c
!
!
      csph_grp_c%block_name = hd_block
      call init_c_i_array_label(hd_num_nod_grp,                         &
     &                          csph_grp_c%group_name_ctl)
      call init_int_ctl_array_label(hd_num_nod_layer,                   &
     &                              csph_grp_c%group_layer_ctl)
!
      end subroutine init_ctl_node_bc_4_shell
!
!   --------------------------------------------------------------------
!
      subroutine init_ctl_ele_bc_4_shell(hd_block, csph_grp_c)
!
      character(len=kchara), intent(in) :: hd_block
      type(cubed_sph_group_ctl), intent(inout) :: csph_grp_c
!
!
      csph_grp_c%block_name = hd_block
      call init_c_i_array_label(hd_num_ele_grp,                         &
     &                          csph_grp_c%group_name_ctl)
      call init_int_ctl_array_label(hd_num_ele_layer,                   &
     &                              csph_grp_c%group_layer_ctl)
!
      end subroutine init_ctl_ele_bc_4_shell
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine read_ctl_node_bc_4_shell(hd_block, csph_grp_c, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(cubed_sph_group_ctl), intent(inout) :: csph_grp_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(csph_grp_c%flag_cubed_sph_grp_def) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_array_c_i(c_buf%id_file, hd_num_nod_grp,      &
     &                              csph_grp_c%group_name_ctl, c_buf)
        call read_control_array_i1(c_buf%id_file, hd_num_nod_layer,     &
     &                             csph_grp_c%group_layer_ctl, c_buf)
      end do
      csph_grp_c%flag_cubed_sph_grp_def = .TRUE.
!
      end subroutine read_ctl_node_bc_4_shell
!
!   --------------------------------------------------------------------
!
      subroutine read_ctl_ele_bc_4_shell(hd_block, csph_grp_c, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(cubed_sph_group_ctl), intent(inout) :: csph_grp_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(csph_grp_c%flag_cubed_sph_grp_def) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_array_c_i(c_buf%id_file, hd_num_ele_grp,      &
     &                              csph_grp_c%group_name_ctl, c_buf)
        call read_control_array_i1(c_buf%id_file, hd_num_ele_layer,     &
     &                             csph_grp_c%group_layer_ctl, c_buf)
      end do
      csph_grp_c%flag_cubed_sph_grp_def = .TRUE.
!
      end subroutine read_ctl_ele_bc_4_shell
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine write_ctl_data_cubed_sph_group(csph_grp_c, c_buf)
!
      use write_control_elements
!
      type(cubed_sph_group_ctl), intent(in) :: csph_grp_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(csph_grp_c%flag_cubed_sph_grp_def .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       csph_grp_c%block_name)
      call write_control_array_c_i(c_buf%id_file, c_buf%level,          &
     &                             csph_grp_c%group_name_ctl)
      call write_control_array_i1(c_buf%id_file, c_buf%level,           &
     &                            csph_grp_c%group_layer_ctl)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      csph_grp_c%block_name)
!
      end subroutine write_ctl_data_cubed_sph_group
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_cubed_sph_group
