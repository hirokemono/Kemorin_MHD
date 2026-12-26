!>@file   t_ctl_data_SGS_filter.f90
!!@brief  module t_ctl_data_SGS_filter
!!
!!@author H. Matsui
!!@date Programmed in Apr., 2012
!
!>@brief  Structure for filtering controls
!!
!!@verbatim
!!      subroutine init_control_SGS_filter_label(hd_block, sphf_ctl)
!!      subroutine read_control_4_SGS_filter(hd_block, sphf_ctl, c_buf)
!!      subroutine read_control_items_SGS_filter(sphf_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(sph_filter_ctl_type), intent(inout) :: sphf_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_control_4_SGS_filter(sphf_ctl, c_buf)
!!      subroutine write_control_items_SGS_filter(sphf_ctl, c_buf)
!!        type(sph_filter_ctl_type), intent(in) :: sphf_ctl
!!        integer(kind = kint), intent(inout) :: level
!!
!!      subroutine reset_control_4_SGS_filter(sphf_ctl)
!!        type(sph_filter_ctl_type), intent(inout) :: sphf_ctl
!!
!!      subroutine copy_control_4_SGS_filter(org_sphf_c, new_sphf_c)
!!        type(sph_filter_ctl_type), intent(in) :: org_sphf_c
!!        type(sph_filter_ctl_type), intent(inout) :: new_sphf_c
!!!!!!!!!  filter Model !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!
!!    3d_filtering_ctl
!!      whole_area:   filtering groups for whole domain
!!      fluid_area:   filtering groups for fluid region
!!
!!    filter_4_eqs_ctl:   filtering area for each equation
!!                      (whole_filtering of fluid filtering)
!!          momentum_filter_ctl:     momentum equation
!!          heat_filter_ctl:         heat equation
!!          induction_filter_ctl:    inducition equation
!!          composition_filter_ctl:  composition equation
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!        begin sph_filter_ctl
!!          sph_filter_type      'gaussian'
!!!          sph_filter_type      'cutoff'
!!          radial_filter_type   'gaussian'
!!          number_of_moments
!!          radial_filter_width     1.0
!!          sphere_filter_width     1.0
!!        end   sph_filter_ctl
!!        begin sph_filter_ctl
!!          sph_filter_type      'recursive'
!!          radial_filter_type   'recursive'
!!          number_of_moments
!!          radial_filter_width     2.0
!!          sphere_filter_width     2.0
!!          sphere_filter_width     2.0
!!          first_reference_filter_ID    1
!!          second_reference_filter_ID   1
!!        end   sph_filter_ctl
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!!
!
      module t_ctl_data_SGS_filter
!
      use m_precision
!
      use m_machine_parameter
      use skip_comment_f
      use t_read_control_elements
      use t_control_array_character
      use t_control_array_real
      use t_control_array_integer
      use t_control_array_character
!
      implicit  none
!
!
!>        Structure for spherical shell filter
      type sph_filter_ctl_type
!>        Block name
        character(len=kchara) :: block_name = 'sph_filter_ctl'
!>        Structure of sphere filter type
        type(read_character_item) :: sph_filter_type_ctl
!>        Structure of radial filter type
        type(read_character_item) :: radial_filter_type_ctl
!>        Structure for number of moments of filter
        type(read_integer_item) :: maximum_moments_ctl
!>        Structure for radial filter width
        type(read_real_item) :: sphere_filter_width_ctl
!>        Structure for horizontal filter width
        type(read_real_item) :: radial_filter_width_ctl
!
!>        Structure of first reference filter
        type(read_integer_item) :: first_reference_ctl
!>        Structure of second reference filter
        type(read_integer_item) :: second_reference_ctl
!
        logical :: flag_sph_filter_ctl = .FALSE.
      end type sph_filter_ctl_type
!
!
!    4th level for SGS model
!
      character(len=kchara), parameter, private                         &
     &             :: hd_sph_filter_type =    'sph_filter_type'
      character(len=kchara), parameter, private                         &
     &             :: hd_radial_filter_type = 'radial_filter_type'
      character(len=kchara), parameter, private                         &
     &             :: hd_max_mom = 'number_of_moments'
      character(len=kchara), parameter, private                         &
     &             :: hd_radial_filter_w = 'radial_filter_width'
      character(len=kchara), parameter, private                         &
     &             :: hd_sphere_filter_w = 'sphere_filter_width'
      character(len=kchara), parameter, private                         &
     &             :: hd_1st_reference = 'first_reference_filter_ID'
      character(len=kchara), parameter, private                         &
     &             :: hd_2nd_reference = 'second_reference_filter_ID'
!
      integer(kind = kint), parameter, private                          &
     &             :: maxlen = max(len_trim(hd_sph_filter_type),        &
     &                             len_trim(hd_radial_filter_type),     &
     &                             len_trim(hd_max_mom),                &
     &                             len_trim(hd_radial_filter_w),        &
     &                             len_trim(hd_sphere_filter_w),        &
     &                             len_trim(hd_1st_reference),          &
     &                             len_trim(hd_2nd_reference))
!
!   --------------------------------------------------------------------
!
      contains
!
!   --------------------------------------------------------------------
!
      subroutine read_control_4_SGS_filter(hd_block, sphf_ctl, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(sph_filter_ctl_type), intent(inout) :: sphf_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(sphf_ctl%flag_sph_filter_ctl) return
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_items_SGS_filter(sphf_ctl, c_buf)
      end do
      sphf_ctl%flag_sph_filter_ctl = .TRUE.
!
      end subroutine read_control_4_SGS_filter
!
!   --------------------------------------------------------------------
!
      subroutine write_control_4_SGS_filter(sphf_ctl, c_buf)
!
      use write_control_elements
!
      type(sph_filter_ctl_type), intent(in) :: sphf_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(sphf_ctl%flag_sph_filter_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       sphf_ctl%block_name)
      call write_control_items_SGS_filter(sphf_ctl, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      sphf_ctl%block_name)
!
      end subroutine write_control_4_SGS_filter
!
!   --------------------------------------------------------------------
!
      subroutine init_control_SGS_filter_label(hd_block, sphf_ctl)
!
      character(len=kchara), intent(in) :: hd_block
      type(sph_filter_ctl_type), intent(inout) :: sphf_ctl
!
!
      sphf_ctl%block_name = hd_block
!
      call init_chara_ctl_item_label(hd_sph_filter_type,                &
     &                               sphf_ctl%sph_filter_type_ctl)
      call init_chara_ctl_item_label(hd_radial_filter_type,             &
     &                               sphf_ctl%radial_filter_type_ctl)
!
      call init_int_ctl_item_label(hd_max_mom,                          &
     &                             sphf_ctl%maximum_moments_ctl)
      call init_int_ctl_item_label(hd_1st_reference,                    &
     &                             sphf_ctl%first_reference_ctl)
      call init_int_ctl_item_label(hd_2nd_reference,                    &
     &                             sphf_ctl%second_reference_ctl)
!
      call init_real_ctl_item_label(hd_radial_filter_w,                 &
     &                              sphf_ctl%radial_filter_width_ctl)
      call init_real_ctl_item_label(hd_sphere_filter_w,                 &
     &                              sphf_ctl%sphere_filter_width_ctl)
!
      end subroutine init_control_SGS_filter_label
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine reset_control_4_SGS_filter(sphf_ctl)
!
      type(sph_filter_ctl_type), intent(inout) :: sphf_ctl
!
!
      sphf_ctl%sph_filter_type_ctl%iflag = 0
      sphf_ctl%maximum_moments_ctl%iflag = 0
!
      sphf_ctl%radial_filter_width_ctl%iflag = 0
      sphf_ctl%sphere_filter_width_ctl%iflag = 0
!
      end subroutine reset_control_4_SGS_filter
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine copy_control_4_SGS_filter(org_sphf_c, new_sphf_c)
!
      type(sph_filter_ctl_type), intent(in) :: org_sphf_c
      type(sph_filter_ctl_type), intent(inout) :: new_sphf_c
!
!
      new_sphf_c%block_name =          org_sphf_c%block_name
      new_sphf_c%flag_sph_filter_ctl = org_sphf_c%flag_sph_filter_ctl
      call copy_chara_ctl(org_sphf_c%sph_filter_type_ctl,               &
     &                    new_sphf_c%sph_filter_type_ctl)
      call copy_chara_ctl(org_sphf_c%radial_filter_type_ctl,            &
     &                     new_sphf_c%radial_filter_type_ctl)
!
      call copy_integer_ctl(org_sphf_c%maximum_moments_ctl,             &
     &                     new_sphf_c%maximum_moments_ctl)
!
      call copy_real_ctl(org_sphf_c%sphere_filter_width_ctl,            &
     &                     new_sphf_c%sphere_filter_width_ctl)
      call copy_real_ctl(org_sphf_c%radial_filter_width_ctl,            &
     &                     new_sphf_c%radial_filter_width_ctl)
!
      end subroutine copy_control_4_SGS_filter
!
!   --------------------------------------------------------------------
!
      subroutine read_control_items_SGS_filter(sphf_ctl, c_buf)
!
      type(sph_filter_ctl_type), intent(inout) :: sphf_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_chara_ctl_type(c_buf, hd_sph_filter_type,               &
     &                         sphf_ctl%sph_filter_type_ctl)
      call read_chara_ctl_type(c_buf, hd_radial_filter_type,            &
     &                         sphf_ctl%radial_filter_type_ctl)
!
      call read_integer_ctl_type(c_buf, hd_max_mom,                     &
     &                           sphf_ctl%maximum_moments_ctl)
      call read_integer_ctl_type(c_buf, hd_1st_reference,               &
     &                           sphf_ctl%first_reference_ctl)
      call read_integer_ctl_type(c_buf, hd_2nd_reference,               &
     &                           sphf_ctl%second_reference_ctl)
!
      call read_real_ctl_type(c_buf, hd_radial_filter_w,                &
     &                        sphf_ctl%radial_filter_width_ctl)
      call read_real_ctl_type(c_buf, hd_sphere_filter_w,                &
     &                        sphf_ctl%sphere_filter_width_ctl)
!
      end subroutine read_control_items_SGS_filter
!
!   --------------------------------------------------------------------
!
      subroutine write_control_items_SGS_filter(sphf_ctl, c_buf)
!
      type(sph_filter_ctl_type), intent(in) :: sphf_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    sphf_ctl%sph_filter_type_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    sphf_ctl%radial_filter_type_ctl)
!
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &    sphf_ctl%maximum_moments_ctl)
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &    sphf_ctl%radial_filter_width_ctl)
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &    sphf_ctl%sphere_filter_width_ctl)
!
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &    sphf_ctl%first_reference_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &    sphf_ctl%second_reference_ctl)
!
      end subroutine write_control_items_SGS_filter
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_SGS_filter
