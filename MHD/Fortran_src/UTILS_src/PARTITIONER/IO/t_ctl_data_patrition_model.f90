!>@file   t_ctl_data_patrition_model.f90
!!@brief  module t_ctl_data_patrition_model
!!
!!@author H. Matsui
!!@date Programmed in Sep., 2007
!
!>@brief  Control data for partitioner
!!
!!@verbatim
!!      subroutine dealloc_ctl_data_4_decomp(part_mdl_c)
!!      subroutine init_ctl_data_4_decomp(hd_block, part_mdl_c)
!!      subroutine read_ctl_data_4_decomp(hd_block, part_mdl_c, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(patrition_model_control), intent(inout) :: part_mdl_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
!
      module t_ctl_data_patrition_model
!
      use m_precision
!
      use t_read_control_elements
      use t_control_array_integer
      use t_control_array_character
      use t_control_array_charaint
      use t_ctl_data_part_ordering
      use skip_comment_f
!
      implicit    none
!
!
      type patrition_model_control
        character(len = kchara) :: block_name = 'decompose_ctl'
!
!>        Patitioning method
        type(read_character_item) :: part_method_ctl
!
!>        Structure for list of bisection
!!@n        RCB_dir_ctl%c_tbl: Direction of bisectioning
!!@n        RCB_dir_ctl%ivec: Number of decomposition
        type(ctl_array_ci) :: RCB_dir_ctl
!
!>        Structure for number of subdomains
!!@n        ndomain_section_ctl%c_tbl:  Direction of sectioning
!!@n        ndomain_section_ctl%ivect:  Number of domains
        type(ctl_array_ci) :: ndomain_section_ctl
!
!>        Structure for element group list for layering
!!@n        ele_grp_layering_ctl%c_tbl:  list of element group
        type(ctl_array_chara) :: ele_grp_layering_ctl
!
!>        File name for sphere file data
        type(read_character_item) :: sphere_file_name_ctl
!>        File name for MeTiS imput
        type(read_character_item) :: metis_input_file_ctl
!>        File name for MeTiS domain file
        type(read_character_item) :: metis_domain_file_ctl
!
!>        File name for domain grouping file name
        type(read_character_item) :: domain_group_file_ctl
!
!>        File name for finer mesh file prefix
        type(read_character_item) :: finer_mesh_head_ctl
!>        File format for finer mesh file prefix
        type(read_character_item) :: finer_mesh_fmt_ctl
!
!>        File name for interpolation table for finer mesh file
        type(read_character_item) :: itp_tbl_head_ctl
!>        File format for finer mesh file
        type(read_character_item) :: itp_tbl_format_ctl
!
        logical :: flag_decomp_ctl = .FALSE.
      end type patrition_model_control
!
!
      character(len=kchara), parameter, private                         &
     &         :: hd_part_method = 'partitioning_method_ctl'
      character(len=kchara), parameter, private                         &
     &         :: hd_sleeve_level = 'sleeve_level_ctl'
!
!     RCB
      character(len=kchara), parameter, private                         &
     &         :: hd_num_rcb = 'RCB_dir_ctl'
!
!     ES
      character(len=kchara), parameter, private                         &
     &         :: hd_num_es = 'dir_domain_ctl'
!
!     layered_ES_ctl
      character(len=kchara), parameter, private                         &
     &         :: hd_num_r_layerd = 'radial_layering_grp_ctl'
!
!     cubed sphere
      character(len=kchara), parameter, private                         &
     &         :: hd_sph_sf_file = 'sphere_file_name_ctl'
!
!     metis input
      character(len=kchara), parameter, private                         &
     &         :: hd_metis_in_file = 'metis_input_file_ctl'
!
!     metis resules
      character(len=kchara), parameter, private                         &
     &         :: hd_metis_dom_file = 'metis_domain_file_ctl'
!
!     grouping data file
      character(len=kchara), parameter                                  &
     &         :: hd_domain_tbl_file = 'domain_group_file_ctl'
      character(len=kchara), parameter                                  &
     &         :: hd_fine_mesh_file = 'finer_mesh_head_ctl'
      character(len=kchara), parameter                                  &
     &         :: hd_fine_fmt_file = 'finer_mesh_fmt_ctl'
      character(len=kchara), parameter                                  &
     &         :: hd_fine_itp_file = 'interpolate_tbl_head'
      character(len=kchara), parameter, private                         &
     &         :: hd_fmt_itp_tbl = 'interpolate_table_format_ctl'
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine dealloc_ctl_data_4_decomp(part_mdl_c)
!
      type(patrition_model_control), intent(inout) :: part_mdl_c
!
!
      call dealloc_control_array_c_i(part_mdl_c%RCB_dir_ctl)
      call dealloc_control_array_c_i(part_mdl_c%ndomain_section_ctl)
      call dealloc_control_array_chara(part_mdl_c%ele_grp_layering_ctl)
!
      part_mdl_c%part_method_ctl%iflag = 0
!
      part_mdl_c%sphere_file_name_ctl%iflag = 0
      part_mdl_c%metis_input_file_ctl%iflag = 0
      part_mdl_c%metis_domain_file_ctl%iflag = 0
!
      part_mdl_c%domain_group_file_ctl%iflag = 0
!
      part_mdl_c%finer_mesh_head_ctl%iflag = 0
      part_mdl_c%finer_mesh_fmt_ctl%iflag = 0
!
      part_mdl_c%itp_tbl_head_ctl%iflag = 0
      part_mdl_c%itp_tbl_format_ctl%iflag = 0
!
      part_mdl_c%flag_decomp_ctl = .FALSE.
!
      end subroutine dealloc_ctl_data_4_decomp
!
! -----------------------------------------------------------------------
!
      subroutine init_ctl_data_4_decomp(hd_block, part_mdl_c)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(patrition_model_control), intent(inout) :: part_mdl_c
!
!
      part_mdl_c%block_name = hd_block
      call init_c_i_array_label(hd_num_rcb, part_mdl_c%RCB_dir_ctl)
      call init_c_i_array_label(hd_num_es,                              &
     &                            part_mdl_c%ndomain_section_ctl)
      call init_chara_ctl_array_label(hd_num_r_layerd,                  &
     &                           part_mdl_c%ele_grp_layering_ctl)
!
      call init_chara_ctl_item_label(hd_part_method,                    &
     &                         part_mdl_c%part_method_ctl)
      call init_chara_ctl_item_label(hd_sph_sf_file,                    &
     &                         part_mdl_c%sphere_file_name_ctl)
      call init_chara_ctl_item_label(hd_metis_in_file,                  &
     &                         part_mdl_c%metis_input_file_ctl)
      call init_chara_ctl_item_label(hd_metis_dom_file,                 &
     &                         part_mdl_c%metis_domain_file_ctl)
      call init_chara_ctl_item_label(hd_fine_mesh_file,                 &
     &                         part_mdl_c%finer_mesh_head_ctl)
      call init_chara_ctl_item_label(hd_fine_fmt_file,                  &
     &                         part_mdl_c%finer_mesh_fmt_ctl)
      call init_chara_ctl_item_label(hd_fine_itp_file,                  &
     &                         part_mdl_c%itp_tbl_head_ctl)
      call init_chara_ctl_item_label(hd_domain_tbl_file,                &
     &                         part_mdl_c%domain_group_file_ctl)
      call init_chara_ctl_item_label(hd_fmt_itp_tbl,                    &
     &                         part_mdl_c%itp_tbl_format_ctl)
!
      end subroutine init_ctl_data_4_decomp
!
! -----------------------------------------------------------------------
!
      subroutine read_ctl_data_4_decomp(hd_block, part_mdl_c, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(patrition_model_control), intent(inout) :: part_mdl_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(part_mdl_c%flag_decomp_ctl) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_array_c_i(hd_num_rcb,                         &
     &                           part_mdl_c%RCB_dir_ctl, c_buf)
        call read_control_array_c_i(hd_num_es,                          &
     &                           part_mdl_c%ndomain_section_ctl, c_buf)
        call read_control_array_c1(c_buf%id_file, hd_num_r_layerd,      &
     &      part_mdl_c%ele_grp_layering_ctl, c_buf)
!
!
        call read_chara_ctl_type(c_buf, hd_part_method,                 &
     &                           part_mdl_c%part_method_ctl)
        call read_chara_ctl_type(c_buf, hd_sph_sf_file,                 &
     &                           part_mdl_c%sphere_file_name_ctl)
        call read_chara_ctl_type(c_buf, hd_metis_in_file,               &
     &                           part_mdl_c%metis_input_file_ctl)
        call read_chara_ctl_type(c_buf, hd_metis_dom_file,              &
     &                           part_mdl_c%metis_domain_file_ctl)
        call read_chara_ctl_type(c_buf, hd_fine_mesh_file,              &
     &                           part_mdl_c%finer_mesh_head_ctl)
        call read_chara_ctl_type(c_buf, hd_fine_fmt_file,               &
     &                           part_mdl_c%finer_mesh_fmt_ctl)
        call read_chara_ctl_type(c_buf, hd_fine_itp_file,               &
     &                           part_mdl_c%itp_tbl_head_ctl)
        call read_chara_ctl_type(c_buf, hd_domain_tbl_file,             &
     &                           part_mdl_c%domain_group_file_ctl)
        call read_chara_ctl_type(c_buf, hd_fmt_itp_tbl,                 &
     &                           part_mdl_c%itp_tbl_format_ctl)
      end do
      part_mdl_c%flag_decomp_ctl = .TRUE.
!
      end subroutine read_ctl_data_4_decomp
!
! -----------------------------------------------------------------------
!
      end module t_ctl_data_patrition_model

