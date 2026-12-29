!>@file   t_ctl_data_sph_util_file.f90
!!@brief  module t_ctl_data_sph_util_file
!!
!!@author H. Matsui
!!@date Programmed in Aug., 2011
!
!> @brief Control data structure for spectr data utilities
!!
!!@verbatim
!!      subroutine reset_ctl_data_sspec_util_files(spu_file_c)
!!      subroutine init_ctl_data_sspec_util_files(hd_block, spu_file_c)
!!      subroutine read_ctl_data_sspec_util_files(hd_block,             &
!!     &                                          spu_file_c, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(sph_spectr_util_files_ctl), intent(inout) :: spu_file_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_ctl_data_sspec_util_files(spu_file_c, c_buf)
!!        type(sph_spectr_util_files_ctl), intent(in) :: spu_file_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
!
      module t_ctl_data_sph_util_file
!
      use m_precision
      use m_machine_parameter
      use t_read_control_elements
      use t_control_array_character
      use skip_comment_f
!
      implicit  none
!
      type sph_spectr_util_files_ctl
        character(len=kchara) :: block_name = 'sph_transform_ctl'
!
!
        type(read_character_item) :: zm_spec_file_head_ctl
        type(read_character_item) :: tave_ene_spec_head_ctl
        type(read_character_item) :: ene_spec_head_ctl
        type(read_character_item) :: vol_ene_spec_head_ctl
!
        logical :: flag_sph_util_file_ctl = .FALSE.
      end type sph_spectr_util_files_ctl
!
      character(len=kchara), parameter, private                         &
     &            ::  hd_ene_spec_head =  'energy_spec_head_ctl'
      character(len=kchara), parameter, private                         &
     &            ::  hd_vol_ene_spec_head =  'vol_ene_spec_head_ctl'
!
      character(len=kchara), parameter, private                         &
     &            ::  hd_zm_sph_spec_file   =  'zm_spectr_head_ctl'
      character(len=kchara), parameter, private                         &
     &            ::  hd_tsph_esp_file  =  'ave_ene_spec_head_ctl'
!
      integer(kind = kint), parameter, private                          &
     &            :: maxlen = max(len_trim(hd_ene_spec_head),           &
     &                            len_trim(hd_vol_ene_spec_head),       &
     &                            len_trim(hd_zm_sph_spec_file),        &
     &                            len_trim(hd_tsph_esp_file))
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine reset_ctl_data_sspec_util_files(spu_file_c)
!
      type(sph_spectr_util_files_ctl), intent(inout) :: spu_file_c
!
!
      spu_file_c%ene_spec_head_ctl%iflag = 0
      spu_file_c%vol_ene_spec_head_ctl%iflag = 0
      spu_file_c%zm_spec_file_head_ctl%iflag = 0
      spu_file_c%tave_ene_spec_head_ctl%iflag = 0
!
      spu_file_c%flag_sph_util_file_ctl = .FALSE.
!
      end subroutine reset_ctl_data_sspec_util_files
!
! -----------------------------------------------------------------------
!
      subroutine init_ctl_data_sspec_util_files(hd_block, spu_file_c)
!
      character(len=kchara), intent(in) :: hd_block
      type(sph_spectr_util_files_ctl), intent(inout) :: spu_file_c
!
!
      spu_file_c%block_name = hd_block
      call init_chara_ctl_item_label(hd_ene_spec_head,                  &
     &                               spu_file_c%ene_spec_head_ctl)
      call init_chara_ctl_item_label(hd_vol_ene_spec_head,              &
     &                               spu_file_c%vol_ene_spec_head_ctl)
      call init_chara_ctl_item_label(hd_zm_sph_spec_file,               &
     &                               spu_file_c%zm_spec_file_head_ctl)
      call init_chara_ctl_item_label(hd_tsph_esp_file,                  &
     &                               spu_file_c%tave_ene_spec_head_ctl)
!
      end subroutine init_ctl_data_sspec_util_files
!
! -----------------------------------------------------------------------
!
      subroutine read_ctl_data_sspec_util_files(hd_block,               &
     &                                          spu_file_c, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(sph_spectr_util_files_ctl), intent(inout) :: spu_file_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(spu_file_c%flag_sph_util_file_ctl) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_chara_ctl_type(c_buf, hd_ene_spec_head,               &
     &      spu_file_c%ene_spec_head_ctl)
        call read_chara_ctl_type(c_buf, hd_vol_ene_spec_head,           &
     &      spu_file_c%vol_ene_spec_head_ctl)
        call read_chara_ctl_type(c_buf, hd_zm_sph_spec_file,            &
     &      spu_file_c%zm_spec_file_head_ctl)
        call read_chara_ctl_type(c_buf, hd_tsph_esp_file,               &
     &      spu_file_c%tave_ene_spec_head_ctl)
      end do
      spu_file_c%flag_sph_util_file_ctl = .TRUE.
!
      end subroutine read_ctl_data_sspec_util_files
!
! -----------------------------------------------------------------------
!
      subroutine write_ctl_data_sspec_util_files(spu_file_c, c_buf)
!
      use write_control_elements
!
      type(sph_spectr_util_files_ctl), intent(in) :: spu_file_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(spu_file_c%flag_sph_util_file_ctl .eqv. .FALSE.) return
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       spu_file_c%block_name)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          spu_file_c%ene_spec_head_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          spu_file_c%vol_ene_spec_head_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          spu_file_c%zm_spec_file_head_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          spu_file_c%tave_ene_spec_head_ctl)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      spu_file_c%block_name)
!
      end subroutine write_ctl_data_sspec_util_files
!
! -----------------------------------------------------------------------
!
      end module t_ctl_data_sph_util_file
