!>@file   t_ctl_data_sph_trans_params.f90
!!@brief  module t_ctl_data_sph_trans_params
!!
!!@author H. Matsui
!!@date Programmed in Aug., 2011
!
!> @brief Control data structure for visualization controls
!!
!!@verbatim
!!      subroutine reset_sph_trans_params_ctl(spt_param_c)
!!      subroutine bcast_sph_trans_params_ctl(spt_param_c)
!!      subroutine init_sph_trans_params_ctl(hd_block, spt_param_c)
!!      subroutine read_sph_trans_params_ctl(hd_block,                  &
!!     &                                     spt_param_c, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(sph_trans_util_params_ctl), intent(inout) :: spt_param_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_sph_trans_params_ctl(spt_param_c, c_buf)
!!        type(sph_trans_util_params_ctl), intent(in) :: spt_param_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
!
      module t_ctl_data_sph_trans_params
!
      use m_precision
      use m_machine_parameter
      use t_read_control_elements
      use t_control_array_integer
      use t_control_array_character
      use skip_comment_f
!
      implicit  none
!
      type sph_trans_util_params_ctl
        character(len = kchara) :: block_name = 'spherical_transform'
!
        type(read_character_item) :: zm_spec_file_head_ctl
        type(read_character_item) :: zonal_udt_head_ctl
!
        type(read_character_item) :: cmb_radial_grp_ctl
        type(read_character_item) :: icb_radial_grp_ctl
        type(read_character_item) :: gauss_sph_fhead_ctl
!
        type(read_character_item) :: Legendre_trans_loop_ctl
        type(read_character_item) :: FFT_lib_ctl
        type(read_character_item) :: import_mode_ctl
!
        type(read_integer_item) :: legendre_vector_len_ctl
!
        logical :: flag_sph_trans_params = .FALSE.
      end type sph_trans_util_params_ctl
!
!   2nd level
!
      character(len=kchara), parameter, private                         &
     &      :: hd_sph_transform_mode  =  'Legendre_trans_loop_ctl'
      character(len=kchara), parameter, private                         &
     &      :: hd_FFT_package =  'FFT_library_ctl'
      character(len=kchara), parameter, private                         &
     &      :: hd_import_mode =  'import_table_mode_ctl'
      character(len=kchara), parameter, private                         &
     &      :: hd_legendre_vect_len = 'Legendre_vector_length_ctl'
!
      character(len=kchara), parameter, private                         &
     &             ::  hd_zm_sph_spec_file =  'zm_spectr_head_ctl'
      character(len=kchara), parameter, private                         &
     &             ::  hd_zm_field_file =  'zonal_udt_head_ctl'
!
      character(len=kchara), parameter, private                         &
     &             :: hd_cmb_grp =    'radial_CMB_group_name'
      character(len=kchara), parameter, private                         &
     &             :: hd_icb_grp =  'radial_ICB_group_name'
      character(len=kchara), parameter, private                         &
     &             :: hd_gauss_file_name = 'sph_gauss_coefs_head_ctl'
!
      integer(kind = kint), parameter, private                          &
     &             :: maxlen = max(len_trim(hd_zm_sph_spec_file),       &
     &                             len_trim(hd_zm_field_file),          &
     &                             len_trim(hd_gauss_file_name),        &
     &                             len_trim(hd_cmb_grp),                &
     &                             len_trim(hd_icb_grp),                &
     &                             len_trim(hd_import_mode),            &
     &                             len_trim(hd_FFT_package),            &
     &                             len_trim(hd_sph_transform_mode),     &
     &                             len_trim(hd_legendre_vect_len))
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine reset_sph_trans_params_ctl(spt_param_c)
!
      type(sph_trans_util_params_ctl), intent(inout) :: spt_param_c
!
!
      spt_param_c%legendre_vector_len_ctl%iflag = 0
!
      spt_param_c%zm_spec_file_head_ctl%iflag = 0
      spt_param_c%zonal_udt_head_ctl%iflag = 0
      spt_param_c%cmb_radial_grp_ctl%iflag = 0
      spt_param_c%icb_radial_grp_ctl%iflag = 0
!
      spt_param_c%Legendre_trans_loop_ctl%iflag = 0
      spt_param_c%FFT_lib_ctl%iflag = 0
      spt_param_c%import_mode_ctl%iflag = 0
!
      spt_param_c%gauss_sph_fhead_ctl%iflag = 0
!
      spt_param_c%flag_sph_trans_params = .FALSE.
!
      end subroutine reset_sph_trans_params_ctl
!
! -----------------------------------------------------------------------
!
      subroutine bcast_sph_trans_params_ctl(spt_param_c)
!
      use calypso_mpi
      use calypso_mpi_logical
      use calypso_mpi_char
      use bcast_control_arrays
      use transfer_to_long_integers
!
      type(sph_trans_util_params_ctl), intent(inout) :: spt_param_c
!
!
      call bcast_ctl_type_i1(spt_param_c%legendre_vector_len_ctl)
!
      call bcast_ctl_type_c1(spt_param_c%zm_spec_file_head_ctl)
      call bcast_ctl_type_c1(spt_param_c%zonal_udt_head_ctl)
      call bcast_ctl_type_c1(spt_param_c%cmb_radial_grp_ctl)
      call bcast_ctl_type_c1(spt_param_c%icb_radial_grp_ctl)
!
      call bcast_ctl_type_c1(spt_param_c%Legendre_trans_loop_ctl)
      call bcast_ctl_type_c1(spt_param_c%FFT_lib_ctl)
      call bcast_ctl_type_c1(spt_param_c%import_mode_ctl)
!
      call bcast_ctl_type_c1(spt_param_c%gauss_sph_fhead_ctl)
!
!
      call calypso_mpi_bcast_character                                  &
     &   (spt_param_c%block_name, cast_long(kchara), 0)
      call calypso_mpi_bcast_one_logical                                &
     &   (spt_param_c%flag_sph_trans_params, 0)
!
      end subroutine bcast_sph_trans_params_ctl
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine init_sph_trans_params_ctl(hd_block, spt_param_c)
!
      character(len=kchara), intent(in) :: hd_block
      type(sph_trans_util_params_ctl), intent(inout) :: spt_param_c
!
!
      spt_param_c%block_name = hd_block
      call init_int_ctl_item_label(hd_legendre_vect_len,                &
     &                             spt_param_c%legendre_vector_len_ctl)
!
      call init_chara_ctl_item_label(hd_zm_sph_spec_file,               &
     &                               spt_param_c%zm_spec_file_head_ctl)
      call init_chara_ctl_item_label(hd_zm_field_file,                  &
     &                               spt_param_c%zonal_udt_head_ctl)
      call init_chara_ctl_item_label(hd_cmb_grp,                        &
     &                               spt_param_c%cmb_radial_grp_ctl)
      call init_chara_ctl_item_label(hd_icb_grp,                        &
     &                               spt_param_c%icb_radial_grp_ctl)
!
      call init_chara_ctl_item_label(hd_sph_transform_mode,             &
     &                               spt_param_c%Legendre_trans_loop_ctl)
      call init_chara_ctl_item_label(hd_FFT_package,                    &
     &                               spt_param_c%FFT_lib_ctl)
      call init_chara_ctl_item_label(hd_import_mode,                    &
     &                               spt_param_c%import_mode_ctl)
!
      call init_chara_ctl_item_label(hd_gauss_file_name,                &
     &                               spt_param_c%gauss_sph_fhead_ctl)
!
      end subroutine init_sph_trans_params_ctl
!
! -----------------------------------------------------------------------
!
      subroutine read_sph_trans_params_ctl(hd_block,                    &
     &                                     spt_param_c, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(sph_trans_util_params_ctl), intent(inout) :: spt_param_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(spt_param_c%flag_sph_trans_params) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_integer_ctl_type(c_buf, hd_legendre_vect_len,         &
     &                             spt_param_c%legendre_vector_len_ctl)
!
        call read_chara_ctl_type(c_buf, hd_zm_sph_spec_file,            &
     &                           spt_param_c%zm_spec_file_head_ctl)
        call read_chara_ctl_type(c_buf, hd_zm_field_file,               &
     &                           spt_param_c%zonal_udt_head_ctl)
        call read_chara_ctl_type(c_buf, hd_cmb_grp,                     &
     &                           spt_param_c%cmb_radial_grp_ctl)
        call read_chara_ctl_type(c_buf, hd_icb_grp,                     &
     &                           spt_param_c%icb_radial_grp_ctl)
!
        call read_chara_ctl_type(c_buf, hd_sph_transform_mode,          &
     &                           spt_param_c%Legendre_trans_loop_ctl)
        call read_chara_ctl_type(c_buf, hd_FFT_package,                 &
     &                           spt_param_c%FFT_lib_ctl)
        call read_chara_ctl_type(c_buf, hd_import_mode,                 &
     &                           spt_param_c%import_mode_ctl)
!
        call read_chara_ctl_type(c_buf, hd_gauss_file_name,             &
     &                           spt_param_c%gauss_sph_fhead_ctl)
      end do
      spt_param_c%flag_sph_trans_params = .TRUE.
!
      end subroutine read_sph_trans_params_ctl
!
! -----------------------------------------------------------------------
!
      subroutine write_sph_trans_params_ctl(spt_param_c, c_buf)
!
      use write_control_elements
!
      type(sph_trans_util_params_ctl), intent(in) :: spt_param_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(spt_param_c%flag_sph_trans_params .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       spt_param_c%block_name)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          spt_param_c%zm_spec_file_head_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          spt_param_c%zonal_udt_head_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          spt_param_c%gauss_sph_fhead_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          spt_param_c%icb_radial_grp_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          spt_param_c%cmb_radial_grp_ctl)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          spt_param_c%import_mode_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          spt_param_c%FFT_lib_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          spt_param_c%Legendre_trans_loop_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            spt_param_c%legendre_vector_len_ctl)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      spt_param_c%block_name)
!
      end subroutine write_sph_trans_params_ctl
!
! -----------------------------------------------------------------------
!
      end module t_ctl_data_sph_trans_params
