!>@file   t_ctl_data_sph_util_model.f90
!!@brief  module t_ctl_data_sph_util_model
!!
!!@author H. Matsui
!!@date Programmed in Aug., 2011
!
!> @brief Control data structure for spectr data utilities
!!
!!@verbatim
!!      subroutine dealloc_sph_trans_model_ctl(spu_model_c)
!!      subroutine init_sph_trans_model_ctl_items(hd_block, spu_model_c)
!!      subroutine read_sph_trans_model_ctl(hd_block, spu_model_c, c_buf)
!!      subroutine read_sph_trans_model_ctl_items(spu_model_c, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(sph_spectr_util_model_ctl), intent(inout) :: spu_model_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_sph_trans_model_ctl(spu_model_c, c_buf)
!!        type(sph_spectr_util_model_ctl), intent(in) :: spu_model_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
!
      module t_ctl_data_sph_util_model
!
      use m_precision
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_4_fields
      use t_ctl_data_4_sph_monitor
      use t_control_array_character
      use t_control_array_real
      use t_ctl_data_sph_util_file
      use skip_comment_f
!
      implicit  none
!
!>      Structure of spherical shell utility models
      type sph_spectr_util_model_ctl
        character(len=kchara) :: block_name = 'model'
!
!>        Structure for field information control
        type(field_control) :: fld_ctl
!
        type(read_real_item) :: buoyancy_ratio_ctl
        type(read_real_item) :: thermal_buoyancy_ctl
!
        integer(kind = kint) :: i_sph_trans_model =  0
      end type sph_spectr_util_model_ctl
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_phys_values =  'phys_values_ctl'
      character(len=kchara), parameter, private                         &
     &                    :: hd_time_step = 'time_step_ctl'
      character(len=kchara), parameter, private                         &
     &                    :: hd_buo_ratio =    'buoyancy_ratio_ctl'
      character(len=kchara), parameter, private                         &
     &                    :: hd_thermal_buo =  'thermal_buoyancy_ctl'
!
      integer(kind = kint), parameter, private                          &
     &                    :: maxlen = max(len_trim(hd_buo_ratio),       &
     &                                    len_trim(hd_thermal_buo))
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine dealloc_sph_trans_model_ctl(spu_model_c)
!
      type(sph_spectr_util_model_ctl), intent(inout) :: spu_model_c
!
!
      call dealloc_phys_control(spu_model_c%fld_ctl)
!
      spu_model_c%buoyancy_ratio_ctl%iflag =   0
      spu_model_c%thermal_buoyancy_ctl%iflag = 0
!
      spu_model_c%i_sph_trans_model = 0
!
      end subroutine dealloc_sph_trans_model_ctl
!
! -----------------------------------------------------------------------
!
      subroutine init_sph_trans_model_ctl_items(hd_block, spu_model_c)
!
      use ctl_block_time_steps_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(sph_spectr_util_model_ctl), intent(inout) :: spu_model_c
!
!
      spu_model_c%block_name = hd_block
      call init_phys_data_ctl_label(hd_phys_values,                     &
     &                              spu_model_c%fld_ctl)
!
      call init_real_ctl_item_label(hd_buo_ratio,                       &
     &                              spu_model_c%buoyancy_ratio_ctl)
      call init_real_ctl_item_label(hd_thermal_buo,                     &
     &                              spu_model_c%thermal_buoyancy_ctl)
!
      end subroutine init_sph_trans_model_ctl_items
!
! -----------------------------------------------------------------------
!
      subroutine read_sph_trans_model_ctl(hd_block, spu_model_c, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(sph_spectr_util_model_ctl), intent(inout) :: spu_model_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(spu_model_c%i_sph_trans_model .gt. 0) return
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_sph_trans_model_ctl_items(spu_model_c, c_buf)
      end do
      spu_model_c%i_sph_trans_model = 1
!
      end subroutine read_sph_trans_model_ctl
!
! -----------------------------------------------------------------------
!
      subroutine read_sph_trans_model_ctl_items(spu_model_c, c_buf)
!
      type(sph_spectr_util_model_ctl), intent(inout) :: spu_model_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_phys_data_control(hd_phys_values,                       &
     &                            spu_model_c%fld_ctl, c_buf)
!
      call read_real_ctl_type(c_buf, hd_buo_ratio,                      &
     &                        spu_model_c%buoyancy_ratio_ctl)
      call read_real_ctl_type(c_buf, hd_thermal_buo,                    &
     &                        spu_model_c%thermal_buoyancy_ctl)
!
      end subroutine read_sph_trans_model_ctl_items
!
! -----------------------------------------------------------------------
!
      subroutine write_sph_trans_model_ctl(spu_model_c, c_buf)
!
      use write_control_elements
!
      type(sph_spectr_util_model_ctl), intent(in) :: spu_model_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(spu_model_c%i_sph_trans_model .le. 0) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       spu_model_c%block_name)
      call write_phys_data_control(spu_model_c%fld_ctl, c_buf)
!
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &                         spu_model_c%buoyancy_ratio_ctl)
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &                         spu_model_c%thermal_buoyancy_ctl)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      spu_model_c%block_name)
!
      end subroutine write_sph_trans_model_ctl
!
! -----------------------------------------------------------------------
!
      end module t_ctl_data_sph_util_model
