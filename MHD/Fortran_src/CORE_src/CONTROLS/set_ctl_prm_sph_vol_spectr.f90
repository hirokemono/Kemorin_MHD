!>@file   set_ctl_prm_sph_vol_spectr.f90
!!        module set_ctl_prm_sph_vol_spectr
!!
!! @author H. Matsui
!! @date   Programmed in 2012
!!
!!
!> @brief Set control parameter for monitoring spectrum
!!
!!@verbatim
!!      subroutine set_ctl_prm_base_vol_spectr(smonitor_ctl, v_spectr)
!!        type(sph_monitor_control), intent(in) :: smonitor_ctl
!!        type(sph_vol_mean_squares), intent(inout) :: v_spectr
!!      subroutine set_ctl_params_vol_sph_spectr(v_pwr_ctl, v_spectr)
!!        type(volume_spectr_control), intent(in) :: v_pwr_ctl
!!        type(sph_vol_mean_squares), intent(inout) :: v_spectr
!!
!!      subroutine set_ctl_prm_vol_sph_spectr(v_pwr_ctl, v_spectr)
!!        type(volume_spectr_control), intent(in) :: v_pwr_ctl
!!        type(sph_vol_mean_squares), intent(inout) :: v_spectr
!!      subroutine set_ctl_vol_sph_spectr_range(v_pwr_ctl, v_spectr)
!!        type(volume_spectr_control), intent(in) :: v_pwr_ctl
!!        type(sph_vol_mean_squares), intent(inout) :: v_spectr
!!@endverbatim
      module set_ctl_prm_sph_vol_spectr
!
      use m_precision
      use t_rms_4_sph_spectr
!
      implicit  none
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine set_ctl_prm_base_vol_spectr(smonitor_ctl, v_spectr)
!
      use t_ctl_data_4_sph_monitor
      use t_pickup_sph_spectr_data
      use t_multi_flag_labels
!
      use m_file_format_labels
      use skip_comment_f
!
      type(sph_monitor_control), intent(in) :: smonitor_ctl
      type(sph_vol_mean_squares), intent(inout) :: v_spectr
!
      character(len = kchara) :: input_flag
!
!
      v_spectr%gzip_flag_vol_spec = .FALSE.
      if(smonitor_ctl%volume_pwr_spectr_format%iflag .gt. 0) then
        input_flag = smonitor_ctl%volume_pwr_spectr_format%charavalue
        if(check_mul_flags(input_flag, gzip_flags))                     &
     &                     v_spectr%gzip_flag_vol_spec = .TRUE.
      end if
!
      v_spectr%flag_skip_v_spec_l =  .FALSE.
      if(no_flag(smonitor_ctl%degree_v_spectra_switch%charavalue))      &
     &                           v_spectr%flag_skip_v_spec_l = .TRUE.
      v_spectr%flag_skip_v_spec_m =  .FALSE.
      if(no_flag(smonitor_ctl%order_v_spectra_switch%charavalue))       &
     &                           v_spectr%flag_skip_v_spec_m = .TRUE.
      v_spectr%flag_skip_v_spec_lm = .FALSE.
      if(no_flag(smonitor_ctl%diff_v_lm_spectra_switch%charavalue))     &
     &                           v_spectr%flag_skip_v_spec_lm = .TRUE.
       v_spectr%flag_skip_v_spec_m0 = .FALSE.
      if(no_flag(smonitor_ctl%axis_v_power_switch%charavalue))          &
     &                           v_spectr%flag_skip_v_spec_m0 = .TRUE.
!
      v_spectr%r_inside =  -1.0
      v_spectr%r_outside = -1.0
!
      end subroutine set_ctl_prm_base_vol_spectr
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine set_ctl_params_vol_sph_spectr(v_pwr_ctl, v_spectr)
!
      use t_ctl_data_4_sph_monitor
      use t_pickup_sph_spectr_data
      use t_multi_flag_labels
!
      use m_file_format_labels
      use skip_comment_f
!
      type(volume_spectr_control), intent(in) :: v_pwr_ctl
      type(sph_vol_mean_squares), intent(inout) :: v_spectr
!
      character(len = kchara) :: input_flag
!
!
      v_spectr%iflag_volume_rms_spec                                    &
     &      = v_pwr_ctl%volume_spec_file_ctl%iflag
      if(v_spectr%iflag_volume_rms_spec .gt. 0) then
        v_spectr%fhead_rms_v                                            &
     &     = v_pwr_ctl%volume_spec_file_ctl%charavalue
      end if
!
      v_spectr%iflag_volume_ave_sph                                     &
     &      = v_pwr_ctl%volume_ave_file_ctl%iflag
      if(v_spectr%iflag_volume_ave_sph .gt. 0) then
        v_spectr%fhead_ave = v_pwr_ctl%volume_ave_file_ctl%charavalue
      end if
!
      v_spectr%gzip_flag_vol_spec = .FALSE.
      if(v_pwr_ctl%volume_spec_format_ctl%iflag .gt. 0) then
        input_flag = v_pwr_ctl%volume_spec_format_ctl%charavalue
        if(check_mul_flags(input_flag, gzip_flags))                     &
     &                   v_spectr%gzip_flag_vol_spec = .TRUE.
      end if
!
      call set_ctl_prm_vol_sph_spectr(v_pwr_ctl, v_spectr)
      call set_ctl_vol_sph_spectr_range(v_pwr_ctl, v_spectr)
!
      end subroutine set_ctl_params_vol_sph_spectr
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine set_ctl_prm_vol_sph_spectr(v_pwr_ctl, v_spectr)
!
      use t_ctl_data_4_sph_monitor
      use t_pickup_sph_spectr_data
      use t_multi_flag_labels
!
      use m_file_format_labels
      use skip_comment_f
!
      type(volume_spectr_control), intent(in) :: v_pwr_ctl
      type(sph_vol_mean_squares), intent(inout) :: v_spectr
!
!
      v_spectr%flag_skip_v_spec_l =  .FALSE.
      if(no_flag(v_pwr_ctl%degree_v_spectra_switch%charavalue))         &
     &                           v_spectr%flag_skip_v_spec_l = .TRUE.
      v_spectr%flag_skip_v_spec_m =  .FALSE.
      if(no_flag(v_pwr_ctl%order_v_spectra_switch%charavalue))          &
     &                           v_spectr%flag_skip_v_spec_m = .TRUE.
      v_spectr%flag_skip_v_spec_lm = .FALSE.
      if(no_flag(v_pwr_ctl%diff_v_lm_spectra_switch%charavalue))        &
     &                           v_spectr%flag_skip_v_spec_lm = .TRUE.
       v_spectr%flag_skip_v_spec_m0 = .FALSE.
      if(no_flag(v_pwr_ctl%axis_v_power_switch%charavalue))             &
     &                           v_spectr%flag_skip_v_spec_m0 = .TRUE.
!
      end subroutine set_ctl_prm_vol_sph_spectr
!
! -----------------------------------------------------------------------
!
      subroutine set_ctl_vol_sph_spectr_range(v_pwr_ctl, v_spectr)
!
      use t_ctl_data_4_sph_monitor
!
      use m_file_format_labels
      use skip_comment_f
!
      type(volume_spectr_control), intent(in) :: v_pwr_ctl
      type(sph_vol_mean_squares), intent(inout) :: v_spectr
!
!
      if(v_pwr_ctl%inner_radius_ctl%iflag .gt. 0) then
        v_spectr%r_inside = v_pwr_ctl%inner_radius_ctl%realvalue
      else
        v_spectr%r_inside = -1.0
      end if
!
      if(v_pwr_ctl%outer_radius_ctl%iflag .gt. 0) then
        v_spectr%r_outside = v_pwr_ctl%outer_radius_ctl%realvalue
      else
        v_spectr%r_outside = -1.0
      end if
!
      end subroutine set_ctl_vol_sph_spectr_range
!
! -----------------------------------------------------------------------
!
      end module set_ctl_prm_sph_vol_spectr
