!>@file   input_control_sph_SGS_MHD.f90
!!@brief  module input_control_sph_SGS_MHD
!!
!!@author H.Matsui
!!@date     Programmed by H.Matsui in March, 2015
!
!>@brief  Load mesh and filtering data for MHD simulation
!!
!!@verbatim
!!      subroutine load_control_sph_SGS_MHD(file_name, MHD_ctl, sgs_ctl,&
!!     &          tracer_ctls, viz_ctls, zm_ctls)
!!      subroutine input_control_SPH_SGS_dynamo                         &
!!     &         (ctl_file_name, MHD_files, MHD_ctl, tracer_ctls,       &
!!     &          viz_ctls, zm_ctls, MHD_step, SPH_model,               &
!!     &          SPH_WK, SPH_SGS, SPH_MHD, FEM_dat)
!!        character(len=kchara), intent(in) :: ctl_file_name
!!        type(MHD_file_IO_params), intent(inout) :: MHD_files
!!        type(mhd_simulation_control), intent(inout) :: MHD_ctl
!!        type(tracers_control), intent(inout) ::         tracer_ctls
!!        type(visualization_controls), intent(inout) ::  viz_ctls
!!        type(sph_dynamo_viz_controls), intent(inout) :: zm_ctls
!!        type(MHD_step_param), intent(inout) :: MHD_step
!!        type(SPH_MHD_model_data), intent(inout) :: SPH_model
!!        type(work_SPH_MHD), intent(inout) :: SPH_WK
!!        type(SPH_SGS_structure), intent(inout) :: SPH_SGS
!!        type(SPH_mesh_field_data), intent(inout) :: SPH_MHD
!!        type(FEM_mesh_field_data), intent(inout) :: FEM_dat
!!
!!      subroutine save_control_sph_SGS_MHD(MHD_ctl_name,               &
!!     &          MHD_ctl, sgs_ctl, tracer_ctls, viz_ctls, zm_ctls)
!!        character(len=kchara), intent(in) :: MHD_ctl_name
!!        type(mhd_simulation_control), intent(in) :: MHD_ctl
!!        type(SGS_model_control), intent(in) ::       sgs_ctl
!!        type(tracers_control), intent(in) ::         tracer_ctls
!!        type(visualization_controls), intent(in) ::  viz_ctls
!!        type(sph_dynamo_viz_controls), intent(in) :: zm_ctls
!!@endverbatim
!
!
      module input_control_sph_SGS_MHD
!
      use m_precision
!
      use m_machine_parameter
      use calypso_mpi
!
      use t_control_parameter
      use t_const_spherical_grid
      use t_ctl_data_MHD
      use t_ctl_data_SGS_MHD
      use t_MHD_file_parameter
      use t_MHD_step_parameter
      use t_SPH_MHD_model_data
      use t_SPH_mesh_field_data
      use t_FEM_mesh_field_data
      use t_control_param_vol_grping
      use t_rms_4_sph_spectr
      use t_file_IO_parameter
      use t_sph_boundary_input_data
      use t_bc_data_list
      use t_SPH_SGS_structure
      use t_flex_delta_t_data
      use t_control_data_dynamo_vizs
      use t_work_SPH_MHD
!
      implicit none
!
!>      Structure of the all data of program
      type SGS_SPH_MHD_control
!>        Control data of MHD dynamo model
        type(mhd_simulation_control) ::  MHD_ctl
!>        Control data of SGS model for MHD dynamo
        type(SGS_model_control) ::       SMHD_SGS_ctl
!>        Control data of tracers in MHD dynamo
        type(tracers_control) ::         tracer_ctls
!>        Control data of visualizations
        type(visualization_controls) ::  viz_ctls
!>        Control data of visualizations for MHD dynamo model
        type(sph_dynamo_viz_controls) :: zm_ctls
      end type SGS_SPH_MHD_control

      type(SGS_model_control), save, private :: SMHD_SGS_ctl
!
      private :: load_control_sph_SGS_MHD
      integer(kind=kint), parameter, private :: id_control_MHD = 11
!
! ----------------------------------------------------------------------
!
      contains
!
! ----------------------------------------------------------------------
!
      subroutine load_control_sph_SGS_MHD(file_name, MHD_ctl, sgs_ctl,  &
     &          tracer_ctls, viz_ctls, zm_ctls)
!
      use m_error_IDs
      use bcast_ctl_SGS_MHD_model
      use bcast_control_sph_MHD
      use bcast_control_data_vizs
      use bcast_dynamo_viz_control
      use bcast_control_data_tracers
!
      character(len=kchara), intent(in) :: file_name
      type(mhd_simulation_control), intent(inout) :: MHD_ctl
      type(SGS_model_control), intent(inout) ::       sgs_ctl
      type(tracers_control), intent(inout) ::         tracer_ctls
      type(visualization_controls), intent(inout) ::  viz_ctls
      type(sph_dynamo_viz_controls), intent(inout) :: zm_ctls
!
      type(buffer_for_control) :: c_buf1
!
!
      call init_buffer_for_control(id_control_MHD, file_name,           &
     &                             izero, c_buf1)
      if(my_rank .eq. 0) then
        call read_control_4_sph_SGS_MHD(MHD_ctl, sgs_ctl, tracer_ctls,  &
     &                                  viz_ctls, zm_ctls, c_buf1)
        if(c_buf1%error_file) call calypso_mpi_abort(ierr_file,         &
     &                                        "Missing control file")
!
        if(c_buf1%iend .gt. 0) then
          write(e_message,'(2a)') 'Broken ', trim(c_buf1%file_name)
          call calypso_MPI_abort(ierr_file, e_message)
        end if
      end if
!
      call bcast_sph_mhd_control_data(MHD_ctl)
      call bcast_sgs_ctl(sgs_ctl)
      call bcast_viz_controls(viz_ctls)
      call bcast_tracer_controls(tracer_ctls)
      call s_bcast_dynamo_viz_control(zm_ctls)
!
      end subroutine load_control_sph_SGS_MHD
!
! ----------------------------------------------------------------------
!
      subroutine input_control_SPH_SGS_dynamo                           &
     &         (ctl_file_name, MHD_files, MHD_ctl, tracer_ctls,         &
     &          viz_ctls, zm_ctls, MHD_step, SPH_model,                 &
     &          SPH_WK, SPH_SGS, SPH_MHD, FEM_dat)
!
      use m_error_IDs
!
      use t_time_data
      use set_control_sph_SGS_MHD
      use set_ctl_SPH_SGS_MHD_w_viz
      use sph_file_IO_select
      use set_control_4_SPH_to_FEM
      use sel_make_SPH_mesh_w_LIC
!
      character(len=kchara), intent(in) :: ctl_file_name
      type(MHD_file_IO_params), intent(inout) :: MHD_files
      type(mhd_simulation_control), intent(inout) ::  MHD_ctl
      type(tracers_control), intent(inout) ::         tracer_ctls
      type(visualization_controls), intent(inout) ::  viz_ctls
      type(sph_dynamo_viz_controls), intent(inout) :: zm_ctls
!
      type(MHD_step_param), intent(inout) :: MHD_step
      type(SPH_MHD_model_data), intent(inout) :: SPH_model
      type(work_SPH_MHD), intent(inout) :: SPH_WK
!
      type(SPH_SGS_structure), intent(inout) :: SPH_SGS
      type(SPH_mesh_field_data), intent(inout) :: SPH_MHD
      type(FEM_mesh_field_data), intent(inout) :: FEM_dat
!
!  Read control file
      if(iflag_debug.eq.1) write(*,*) 'load_control_sph_SGS_MHD'
      call load_control_sph_SGS_MHD(ctl_file_name, MHD_ctl,             &
     &    SMHD_SGS_ctl, tracer_ctls, viz_ctls, zm_ctls)
!
!  Set parameters from control
      if(iflag_debug.eq.1) write(*,*) 'set_control_4_SPH_SGS_MHD'
      call set_control_4_SPH_SGS_MHD                                    &
     &   (MHD_ctl, SMHD_SGS_ctl, MHD_files, SPH_model%bc_IO,            &
     &    SPH_model%refs, SPH_SGS%SGS_par, SPH_SGS%dynamic, MHD_step,   &
     &    SPH_model%MHD_prop, SPH_model%MHD_BC, SPH_WK%trans_p,         &
     &    SPH_WK%trns_WK, SPH_MHD%sph_maker)
!
      call set_fields_SPH_SGS_MHD_w_viz                                 &
     &   (MHD_ctl%model_ctl, SPH_SGS%SGS_par, SPH_model%MHD_prop,       &
     &    SPH_MHD%fld, FEM_dat%field)
      call s_set_ctl_SPH_SGS_MHD_w_viz(MHD_ctl, zm_ctls,                &
     &    SPH_model%MHD_BC, SPH_MHD%sph, SPH_MHD%fld,                   &
     &    SPH_WK%monitor, FEM_dat%nod_mntr)
      call dealloc_sgs_ctl(SMHD_SGS_ctl)
      call dealloc_sph_mhd_ctl_data(MHD_ctl)
!
!  Load spherical shell table
      if(iflag_debug.eq.1) write(*,*) 'load_para_SPH_and_FEM_w_LIC'
      call load_para_SPH_and_FEM_w_LIC                                  &
     &   (MHD_files%FEM_mesh_flags, MHD_files%sph_file_param,           &
     &    SPH_MHD, FEM_dat%geofem, MHD_files%mesh_file_IO)
!
      call sph_boundary_IO_control                                      &
     &   (SPH_model%MHD_prop, SPH_model%MHD_BC, SPH_model%bc_IO)
!
!   Set initial time into time data
      if (iflag_debug.eq.1) write(*,*) 'copy_delta_t'
      call copy_delta_t(MHD_step%init_d, MHD_step%time_d)
!
      end subroutine input_control_SPH_SGS_dynamo
!
! ----------------------------------------------------------------------
!
      subroutine save_control_sph_SGS_MHD(MHD_ctl_name,                 &
     &          MHD_ctl, sgs_ctl, tracer_ctls, viz_ctls, zm_ctls)
!
      use calypso_mpi
      use ctl_data_platforms_IO
      use ctl_data_4_time_steps_IO
!
      character(len=kchara), intent(in) :: MHD_ctl_name
      type(mhd_simulation_control), intent(in) :: MHD_ctl
      type(SGS_model_control), intent(in) ::       sgs_ctl
      type(tracers_control), intent(in) ::         tracer_ctls
      type(visualization_controls), intent(in) ::  viz_ctls
      type(sph_dynamo_viz_controls), intent(in) :: zm_ctls
!
      type(buffer_for_control) :: c_buf1
!
!
      call init_buffer_for_control(id_control_MHD, MHD_ctl_name,        &
     &                             izero, c_buf1)
      call write_control_file_sph_SGS_MHD(MHD_ctl, sgs_ctl,             &
     &                          tracer_ctls, viz_ctls, zm_ctls, c_buf1)
!
      end subroutine save_control_sph_SGS_MHD
!
!  ---------------------------------------------------------------------
!
      end module input_control_sph_SGS_MHD
