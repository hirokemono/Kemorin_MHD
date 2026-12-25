!>@file   t_ctl_data_cubed_sphere_def.f90
!!        module t_ctl_data_cubed_sphere_def
!!
!!@author H. Matsui
!!@date Programmed in Apr., 2006
!!
!>@brief  Control block for cubed sphere configuration
!!
!!@verbatim
!!      subroutine dealloc_ctl_data_cubed_sph_def(cbs_def_c)
!!        type(cubed_sph_define_ctl), intent(inout) :: cbs_def_c
!!      subroutine init_ctl_data_cubed_sph_def(hd_block, cbs_def_c)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(cubed_sph_define_ctl), intent(inout) :: cbs_def_c
!!      subroutine read_ctl_data_cubed_sph_def(hd_block,                &
!!     &                                       cbs_def_c, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(cubed_sph_define_ctl), intent(inout) :: cbs_def_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_ctl_data_cubed_sph_def(cbs_def_c, c_buf)
!!        type(cubed_sph_define_ctl), intent(in) :: cbs_def_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
!
      module t_ctl_data_cubed_sphere_def
!
      use m_precision
      use m_constants
!
      use skip_comment_f
      use t_read_control_elements
      use t_control_array_integer
      use t_control_array_character
      use t_control_array_intreal
!
      implicit none
!
!
      type cubed_sph_define_ctl
        character(len = kchara) :: block_name = 'cubed_sphere_def'
!
!>       Structure for radial points
!!@n      radial_pnt_ctl%ivec:  radial address
!!@n      radial_pnt_ctl%vect:  radius
        type(ctl_array_ir) :: radial_pnt_ctl
!>       Structure for radial points
!!@n      edge_latitude_ctl%ivec:  radial address
!!@n      edge_latitude_ctl%vect:  radius
        type(ctl_array_ir) :: edge_latitude_ctl
!
!>        Cubed sphere shape control
        type(read_character_item) :: domain_shape_ctl
!>        Cubed sphere shape control
        type(read_character_item) :: divide_type_ctl
!>        Cubed sphere shape control
        type(read_character_item) :: high_ele_type_ctl
!
!>        Cubed sphere shape control
        type(read_integer_item) :: numele_4_90deg
!>        Cubed sphere shape control
        type(read_integer_item) :: numele_4_vertical_ctl
!>        End layer to be sphere
        type(read_integer_item) :: nend_adjust_ctl
!>        Start layer to set cube
        type(read_integer_item) :: nstart_cube_ctl
!
        logical :: flag_cubed_sph_def = .FALSE.
      end type cubed_sph_define_ctl
!
      character(len=kchara), parameter, private                         &
     &             :: hd_cubed_sph_radius = 'r_layer'
      character(len=kchara), parameter, private                         &
     &             :: hd_edge_latitude =  'edge_latitude_ctl'
!
      character(len=kchara), parameter, private                         &
     &             :: hd_domain_shape =   'domain_shape'
      character(len=kchara), parameter, private                         &
     &             :: hd_divide_def =     'divide_mode'
      character(len=kchara), parameter, private                         &
     &             :: hd_high_ele_type =  'element_type'
      character(len=kchara), parameter, private                         &
     &             :: hd_numele_4_90deg = 'numele_4_90deg'
      character(len=kchara), parameter, private                         &
     &             :: hd_numele_4_vert =  'numele_4_vertical'
      character(len=kchara), parameter, private                         &
     &             :: hd_nend_adjust =    'nend_adjust_ctl'
      character(len=kchara), parameter, private                         &
     &             :: hd_nstart_cube =    'nstart_square_ctl'
!
      integer(kind = kint), parameter, private                          &
     &             :: maxlen = max(len_trim(hd_cubed_sph_radius),       &
     &                             len_trim(hd_edge_latitude),          &
     &                             len_trim(hd_domain_shape),           &
     &                             len_trim(hd_divide_def),             &
     &                             len_trim(hd_high_ele_type),          &
     &                             len_trim(hd_numele_4_90deg),         &
     &                             len_trim(hd_numele_4_vert),          &
     &                             len_trim(hd_nend_adjust),            &
     &                             len_trim(hd_nstart_cube))
!
!   --------------------------------------------------------------------
!
      contains
!
!   --------------------------------------------------------------------
!
      subroutine dealloc_ctl_data_cubed_sph_def(cbs_def_c)
!
      type(cubed_sph_define_ctl), intent(inout) :: cbs_def_c
!
!
      call dealloc_control_array_i_r(cbs_def_c%radial_pnt_ctl)
      call dealloc_control_array_i_r(cbs_def_c%edge_latitude_ctl)
!
      cbs_def_c%numele_4_90deg%iflag = 0
      cbs_def_c%numele_4_vertical_ctl%iflag = 0
      cbs_def_c%nend_adjust_ctl%iflag = 0
      cbs_def_c%nstart_cube_ctl%iflag = 0
!
      cbs_def_c%domain_shape_ctl%iflag =  0
      cbs_def_c%divide_type_ctl%iflag =   0
      cbs_def_c%high_ele_type_ctl%iflag = 0
!
      cbs_def_c%flag_cubed_sph_def = .FALSE.
!
      end subroutine dealloc_ctl_data_cubed_sph_def
!
!   --------------------------------------------------------------------
!
      subroutine init_ctl_data_cubed_sph_def(hd_block, cbs_def_c)
!
      character(len=kchara), intent(in) :: hd_block
      type(cubed_sph_define_ctl), intent(inout) :: cbs_def_c
!
!
      cbs_def_c%block_name = hd_block
      call init_i_r_array_label(hd_cubed_sph_radius,                    &
     &                          cbs_def_c%radial_pnt_ctl)
      call init_i_r_array_label(hd_edge_latitude,                       &
     &                          cbs_def_c%edge_latitude_ctl)
!
!
      call init_chara_ctl_item_label(hd_domain_shape,                   &
     &                               cbs_def_c%domain_shape_ctl)
      call init_chara_ctl_item_label(hd_divide_def,                     &
     &                               cbs_def_c%divide_type_ctl)
      call init_chara_ctl_item_label(hd_high_ele_type,                  &
     &                               cbs_def_c%high_ele_type_ctl)
!
      call init_int_ctl_item_label(hd_numele_4_90deg,                   &
     &                             cbs_def_c%numele_4_90deg)
      call init_int_ctl_item_label(hd_numele_4_vert,                    &
     &                             cbs_def_c%numele_4_vertical_ctl)
      call init_int_ctl_item_label(hd_nend_adjust,                      &
     &                             cbs_def_c%nend_adjust_ctl)
      call init_int_ctl_item_label(hd_nstart_cube,                      &
     &                             cbs_def_c%nstart_cube_ctl)
!
      end subroutine init_ctl_data_cubed_sph_def
!
!   --------------------------------------------------------------------
!
      subroutine read_ctl_data_cubed_sph_def(hd_block,                  &
     &                                       cbs_def_c, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(cubed_sph_define_ctl), intent(inout) :: cbs_def_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(cbs_def_c%flag_cubed_sph_def) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_array_i_r(c_buf%id_file, hd_cubed_sph_radius, &
     &                              cbs_def_c%radial_pnt_ctl, c_buf)
        call read_control_array_i_r(c_buf%id_file, hd_edge_latitude,    &
     &                              cbs_def_c%edge_latitude_ctl, c_buf)
!
!
        call read_chara_ctl_type(c_buf, hd_domain_shape,                &
     &                           cbs_def_c%domain_shape_ctl)
        call read_chara_ctl_type(c_buf, hd_divide_def,                  &
     &                           cbs_def_c%divide_type_ctl)
        call read_chara_ctl_type(c_buf, hd_high_ele_type,               &
     &                           cbs_def_c%high_ele_type_ctl)
!
        call read_integer_ctl_type(c_buf, hd_numele_4_90deg,            &
     &                             cbs_def_c%numele_4_90deg)
        call read_integer_ctl_type(c_buf, hd_numele_4_vert,             &
     &                             cbs_def_c%numele_4_vertical_ctl)
        call read_integer_ctl_type(c_buf, hd_nend_adjust,               &
     &                             cbs_def_c%nend_adjust_ctl)
        call read_integer_ctl_type(c_buf, hd_nstart_cube,               &
     &                             cbs_def_c%nstart_cube_ctl)
      end do
      cbs_def_c%flag_cubed_sph_def = .TRUE.
!
      end subroutine read_ctl_data_cubed_sph_def
!
!   --------------------------------------------------------------------
!
      subroutine write_ctl_data_cubed_sph_def(cbs_def_c, c_buf)
!
      use write_control_elements
!
      type(cubed_sph_define_ctl), intent(in) :: cbs_def_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(cbs_def_c%flag_cubed_sph_def .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       cbs_def_c%block_name)
      call write_control_array_i_r(c_buf%id_file, c_buf%level,          &
     &                             cbs_def_c%radial_pnt_ctl)
      call write_control_array_i_r(c_buf%id_file, c_buf%level,          &
     &                             cbs_def_c%edge_latitude_ctl)
!
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          cbs_def_c%domain_shape_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          cbs_def_c%divide_type_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          cbs_def_c%high_ele_type_ctl)
!
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            cbs_def_c%numele_4_90deg)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            cbs_def_c%numele_4_vertical_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            cbs_def_c%nend_adjust_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            cbs_def_c%nstart_cube_ctl)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      cbs_def_c%block_name)
!
      end subroutine write_ctl_data_cubed_sph_def
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_cubed_sphere_def
