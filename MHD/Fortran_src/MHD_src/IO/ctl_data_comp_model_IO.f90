!
!>@file   ctl_data_comp_model_IO.f90
!!@brief  module ctl_data_comp_model_IO
!!
!!@author H. Matsui
!>@brief   Control of reference temperature for dynamo
!!@date   programmed by H.Matsui and H.Okuda
!!@n                                    on July 2000 (ver 1.1)
!!@n        Modified by H. Matsui on Oct., 2007
!!
!!@verbatim
!!      subroutine init_comp_model_ctl_label(hd_block, refc_ctl)
!!      subroutine read_comp_model_ctl(hd_block, refc_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(reference_temperature_ctl), intent(inout) :: refc_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_comp_model_ctl(refc_ctl, c_buf)
!!        type(reference_temperature_ctl), intent(in) :: refc_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!!!!!!!! model for stratification !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!
!!    ref_temp_ctl: none           (No reference of temperature)
!!                  spherical_shell ( for spherical shell model)
!!                  takepiro        ( takepiro model )
!!                  numerical_solution ( Get numerical solution)
!!                  linear_x        ( propotional to x-direction )
!!                  linear_y        ( propotional to x-direction )
!!                  linear_z        ( propotional to x-direction )
!!
!!
!!    stratified_ctl:   0...off  1...on
!!     stratified_sigma_ctl: intense ofstratification
!!     stratified_width_ctl: width of stratification
!!     stratified_outer_r_ctl: outer boundary of stratification
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!    begin composition_define
!!      filtered_advection_ctl    Off
!!
!!      ref_comp_ctl              spherical_shell
!!      ref_field_file_name      'reference_temp.dat'
!!      begin low_comp_ctl
!!           depth         1.5384615384615384
!!           composition   0.0d0
!!      end  low_comp_ctl
!!      begin high_comp_ctl
!!           depth         0.5384615384615384
!!           composition   1.0d0
!!      end  high_comp_ctl
!!
!!      stratified_ctl            Off
!!      begin takepiro_model_ctl
!!        stratified_sigma_ctl         0.000   end
!!        stratified_width_ctl         0.000   end
!!        stratified_outer_r_ctl       0.000   end
!!      end  takepiro_model_ctl
!!    end  composition_define
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module ctl_data_comp_model_IO
!
      use m_precision
!
      use m_machine_parameter
      use t_read_control_elements
      use t_control_array_character
      use t_control_array_real
      use t_ctl_data_temp_model
      use skip_comment_f
!
      implicit  none
!
!   4th level for temperature define
!
      character(len=kchara), parameter, private                         &
     &    :: hd_filterd_advection = 'filtered_advection_ctl'
!
      character(len=kchara), parameter, private                         &
     &       :: hd_ref_comp =       'ref_comp_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_ref_field_file = 'ref_field_file_name'
      character(len=kchara), parameter, private                         &
     &       :: hd_low_comp =    'low_comp_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_high_comp =   'high_comp_ctl'
!
      character(len=kchara), parameter, private                         &
     &       :: hd_start_ctl =   'stratified_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_takepiro_ctl = 'takepiro_model_ctl'
!
      character(len=kchara), parameter, private                         &
     &       :: hd_comp_diffusion_ctl = 'composite_diffusivity_ctl'
!
      integer(kind = kint), parameter, private                          &
     &       :: maxlen = max(len_trim(hd_filterd_advection),            &
     &                       len_trim(hd_ref_comp),                     &
     &                       len_trim(hd_start_ctl),                    &
     &                       len_trim(hd_ref_field_file))
!
      private :: read_ref_comp_ctl, write_ref_comp_ctl
      private :: init_ref_comp_ctl_label
!
!   --------------------------------------------------------------------
!
      contains
!
!   --------------------------------------------------------------------
!
      subroutine read_comp_model_ctl(hd_block, refc_ctl, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(reference_temperature_ctl), intent(inout) :: refc_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(refc_ctl%i_temp_def .gt. 0) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_ref_comp_ctl(hd_low_comp, refc_ctl%low_ctl, c_buf)
        call read_ref_comp_ctl(hd_high_comp, refc_ctl%high_ctl, c_buf)
        call read_takepiro_ctl(hd_takepiro_ctl,                         &
     &                         refc_ctl%takepiro_ctl, c_buf)
!
        call read_val_diffuse_ctl_data(hd_comp_diffusion_ctl,           &
     &                                 refc_ctl%valuable_diffusion_ctl, &
     &                                 c_buf)
!
        call read_chara_ctl_type                                        &
     &     (c_buf, hd_filterd_advection, refc_ctl%filterd_advect_ctl)
        call read_chara_ctl_type                                        &
     &     (c_buf, hd_ref_comp, refc_ctl%reference_ctl)
        call read_chara_ctl_type                                        &
     &     (c_buf, hd_start_ctl, refc_ctl%stratified_ctl)
        call read_chara_ctl_type                                        &
     &     (c_buf, hd_ref_field_file, refc_ctl%ref_file_ctl)
      end do
      refc_ctl%i_temp_def = 1
!
      end subroutine read_comp_model_ctl
!
!   --------------------------------------------------------------------
!
      subroutine write_comp_model_ctl(refc_ctl, c_buf)
!
      use write_control_elements
!
      type(reference_temperature_ctl), intent(in) :: refc_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(refc_ctl%i_temp_def .le. 0) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       refc_ctl%block_name)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          refc_ctl%filterd_advect_ctl)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          refc_ctl%reference_ctl)
      call write_ref_comp_ctl(refc_ctl%low_ctl, c_buf)
      call write_ref_comp_ctl(refc_ctl%high_ctl, c_buf)
!
      call write_val_diffuse_ctl_data(refc_ctl%valuable_diffusion_ctl,  &
     &                                c_buf)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          refc_ctl%stratified_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          refc_ctl%ref_file_ctl)
      call write_takepiro_ctl(refc_ctl%takepiro_ctl, c_buf)
!
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      refc_ctl%block_name)
!
      end subroutine write_comp_model_ctl
!
!   --------------------------------------------------------------------
!
      subroutine init_comp_model_ctl_label(hd_block, refc_ctl)
!
      character(len=kchara), intent(in) :: hd_block
      type(reference_temperature_ctl), intent(inout) :: refc_ctl
!
!
      refc_ctl%block_name = hd_block
      call init_ref_comp_ctl_label(hd_low_comp, refc_ctl%low_ctl)
      call init_ref_comp_ctl_label(hd_high_comp, refc_ctl%high_ctl)
      call init_takepiro_ctl_label(hd_takepiro_ctl,                     &
     &                             refc_ctl%takepiro_ctl)
      call init_val_diffuse_ctl_label(hd_comp_diffusion_ctl,            &
     &                                refc_ctl%valuable_diffusion_ctl)
!
        call init_chara_ctl_item_label                                  &
     &     (hd_filterd_advection, refc_ctl%filterd_advect_ctl)
        call init_chara_ctl_item_label                                  &
     &     (hd_ref_comp, refc_ctl%reference_ctl)
        call init_chara_ctl_item_label                                  &
     &     (hd_start_ctl, refc_ctl%stratified_ctl)
        call init_chara_ctl_item_label                                  &
     &     (hd_ref_field_file, refc_ctl%ref_file_ctl)
!
      end subroutine init_comp_model_ctl_label
!
!   --------------------------------------------------------------------
!
      end module ctl_data_comp_model_IO
