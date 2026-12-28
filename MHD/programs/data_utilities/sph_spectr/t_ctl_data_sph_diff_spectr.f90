!>@file   t_ctl_data_sph_diff_spectr.f90
!!@brief  module t_ctl_data_sph_diff_spectr
!!
!!@author H. Matsui
!!@date   Programmed  H. Matsui in Apr., 2010
!
!>@brief  control data to take difference of psectr data
!!
!!@verbatim
!!      subroutine init_diff_spectr_file_control(hd_block, file_list)
!!      subroutine reset_diff_spectr_file_control(file_list)
!!      subroutine bcast_diff_spectr_file_control(file_list)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(diff_spectrum_ctl), intent(inout) :: file_list
!!      subroutine read_diff_spectr_file_control(hd_block,              &
!!     &                                         file_list, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(diff_spectrum_ctl), intent(inout) :: file_list
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_diff_spectr_file_control(file_list, c_buf)
!!        type(diff_spectrum_ctl), intent(in) :: file_list
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!    begin file_definition
!!      org_sprctr_prefix        'flux_overline/spectr'
!!      sub_sprctr_prefix        'flux_barbar/spectr'
!!      out_sprctr_prefix        'direct_est/spectr'
!!
!!      org_sprctr_format        'merged_gz'
!!      sub_sprctr_format        'merged_gz'
!!      out_sprctr_format        'merged_gz'
!!    end file_definition
!!@endverbatim
!
      module t_ctl_data_sph_diff_spectr
!
      use m_precision
!
      use t_read_control_elements
      use t_control_array_character
!
      type diff_spectrum_ctl
        character(len = kchara) :: block_name = 'file_definition'
!
        type(read_character_item) :: org_field_head_ctl
        type(read_character_item) :: sub_field_head_ctl
        type(read_character_item) :: out_field_head_ctl
!
        type(read_character_item) :: org_spec_file_fmt_ctl
        type(read_character_item) :: sub_spec_file_fmt_ctl
        type(read_character_item) :: out_spec_file_fmt_ctl
!
        logical :: flag_diff_spectr_ctl
      end type diff_spectrum_ctl
!
      character(len=kchara), parameter, private                         &
     &      :: hd_org_field_prefix =     'org_sprctr_prefix'
      character(len=kchara), parameter, private                         &
     &      :: hd_sub_field_prefix =     'sub_sprctr_prefix'
      character(len=kchara), parameter, private                         &
     &      :: hd_out_field_prefix =     'out_sprctr_prefix'
!
      character(len=kchara), parameter, private                         &
     &      :: hd_org_field_format =     'org_sprctr_format'
      character(len=kchara), parameter, private                         &
     &      :: hd_sub_field_format =     'sub_sprctr_format'
      character(len=kchara), parameter, private                         &
     &      :: hd_out_field_format =     'out_sprctr_format'
!
      integer(kind = kint), parameter, private                          &
     &      :: maxlen = max(len_trim(hd_org_field_prefix),              &
     &                      len_trim(hd_sub_field_prefix),              &
     &                      len_trim(hd_out_field_prefix),              &
     &                      len_trim(hd_org_field_format),              &
     &                      len_trim(hd_sub_field_format),              &
     &                      len_trim(hd_out_field_format))
!
! -------------------------------------------------------------------
!
      contains
!
! -------------------------------------------------------------------
!
      subroutine init_diff_spectr_file_control(hd_block, file_list)
!
      use write_control_elements
!
      character(len=kchara), intent(in) :: hd_block
      type(diff_spectrum_ctl), intent(inout) :: file_list
!
!
      file_list%block_name = hd_block
!
      call init_chara_ctl_item_label(hd_org_field_prefix,               &
     &                               file_list%org_field_head_ctl)
      call init_chara_ctl_item_label(hd_sub_field_prefix,               &
     &                               file_list%sub_field_head_ctl)
      call init_chara_ctl_item_label(hd_out_field_prefix,               &
     &                               file_list%out_field_head_ctl)
      call init_chara_ctl_item_label(hd_org_field_format,               &
     &                               file_list%org_spec_file_fmt_ctl)
      call init_chara_ctl_item_label(hd_sub_field_format,               &
     &                               file_list%sub_spec_file_fmt_ctl)
      call init_chara_ctl_item_label(hd_out_field_format,               &
     &                               file_list%out_spec_file_fmt_ctl)
!
      end subroutine init_diff_spectr_file_control
!
! -----------------------------------------------------------------------
!
      subroutine reset_diff_spectr_file_control(file_list)
!
      type(diff_spectrum_ctl), intent(inout) :: file_list
!
!
      file_list%org_field_head_ctl%iflag = 0
      file_list%sub_field_head_ctl%iflag = 0
      file_list%out_field_head_ctl%iflag = 0
!
      file_list%org_spec_file_fmt_ctl%iflag = 0
      file_list%sub_spec_file_fmt_ctl%iflag = 0
      file_list%out_spec_file_fmt_ctl%iflag = 0
!
      file_list%flag_diff_spectr_ctl = .FALSE.
!
      end subroutine reset_diff_spectr_file_control
!
! -----------------------------------------------------------------------
!
      subroutine bcast_diff_spectr_file_control(file_list)
!
      use calypso_mpi
      use calypso_mpi_char
      use calypso_mpi_logical
      use bcast_control_arrays
      use transfer_to_long_integers
!
      type(diff_spectrum_ctl), intent(inout) :: file_list
!
!
      call bcast_ctl_type_c1(file_list%org_field_head_ctl)
      call bcast_ctl_type_c1(file_list%sub_field_head_ctl)
      call bcast_ctl_type_c1(file_list%out_field_head_ctl)
!
      call bcast_ctl_type_c1(file_list%org_spec_file_fmt_ctl)
      call bcast_ctl_type_c1(file_list%sub_spec_file_fmt_ctl)
      call bcast_ctl_type_c1(file_list%out_spec_file_fmt_ctl)
!
      call calypso_mpi_bcast_character(file_list%block_name,            &
     &                                 cast_long(kchara), 0)
      call calypso_mpi_bcast_one_logical                                &
     &   (file_list%flag_diff_spectr_ctl, 0)
!
      end subroutine bcast_diff_spectr_file_control
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine read_diff_spectr_file_control(hd_block,                &
     &                                         file_list, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(diff_spectrum_ctl), intent(inout) :: file_list
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(file_list%flag_diff_spectr_ctl) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_chara_ctl_type(c_buf, hd_org_field_prefix,            &
     &                           file_list%org_field_head_ctl)
        call read_chara_ctl_type(c_buf, hd_sub_field_prefix,            &
     &                           file_list%sub_field_head_ctl)
        call read_chara_ctl_type(c_buf, hd_out_field_prefix,            &
     &                           file_list%out_field_head_ctl)
        call read_chara_ctl_type(c_buf, hd_org_field_format,            &
     &                           file_list%org_spec_file_fmt_ctl)
        call read_chara_ctl_type(c_buf, hd_sub_field_format,            &
     &                           file_list%sub_spec_file_fmt_ctl)
        call read_chara_ctl_type(c_buf, hd_out_field_format,            &
     &                           file_list%out_spec_file_fmt_ctl)
      end do
      file_list%flag_diff_spectr_ctl = .TRUE.
!
      end subroutine read_diff_spectr_file_control
!
! -----------------------------------------------------------------------
!
      subroutine write_diff_spectr_file_control(file_list, c_buf)
!
      use write_control_elements
!
      type(diff_spectrum_ctl), intent(in) :: file_list
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(file_list%flag_diff_spectr_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       file_list%block_name)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    file_list%sub_field_head_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    file_list%out_field_head_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    file_list%org_spec_file_fmt_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    file_list%sub_spec_file_fmt_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    file_list%out_spec_file_fmt_ctl)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      file_list%block_name)
!
      end subroutine write_diff_spectr_file_control
!
! -----------------------------------------------------------------------
!
      end module  t_ctl_data_sph_diff_spectr
