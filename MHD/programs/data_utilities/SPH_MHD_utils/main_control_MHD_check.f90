!>@file   main_control_MHD_check.f90
!!@brief  program kemorin_control_SGS_MHD_check
!!
!!@author H. Matsui
!!@date Programmed by by H. Matsui in July 2023
!
!>@brief  Main program to check control file for SPH_MHD
!!         with visualizers
!!         Input ontrol file: control_snapshot
!
      program kemorin_control_SGS_MHD_check
!
      use m_precision
      use m_constants
!
      use t_ctl_data_MHD
      use t_ctl_data_SGS_MHD
      use t_control_data_tracers
      use t_control_data_dynamo_vizs
      use write_control_elements
      use ctl_data_SGS_SPH_MHD_IO
!
      implicit none
!
!>      File name for control file
      character(len=kchara) :: MHD_ctl_name
!
      type(mhd_simulation_control) :: MHD_ctl3
!>        Structures for SGS controls
      type(SGS_model_control) :: sgs_ctl3
!>        Structures of visualization controls
      type(visualization_controls) :: viz_ctls3
!>        Structures of tracer
      type(tracers_control) :: tracer_ctls3
!>        Structures of zonal mean controls
      type(sph_dynamo_viz_controls) :: zm_ctls3
!
      type(buffer_for_control) :: c_buf1
      integer(kind=kint), parameter :: id_control_MHD = 11
!
!
      if(command_argument_count() .le. 0) then
        write(*,*) 'check_control_mhd CONTROL_FILE_NAME'
        stop
      end if
      call get_command_argument(1, MHD_ctl_name)
!
      call init_buffer_for_control(id_control_MHD, MHD_ctl_name,        &
     &                             izero, c_buf1)
      call read_control_4_sph_SGS_MHD(MHD_ctl3, sgs_ctl3, tracer_ctls3, &
     &                                viz_ctls3, zm_ctls3, c_buf1)
      if(c_buf1%error_file) stop 'Missing control file'
      if(c_buf1%iend .gt. 0) stop 'Error in control file'
!
!
      write(id_monitor,'(a)') '!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!  '
      write(id_monitor,'(a)') '!  Checked control data'
      write(id_monitor,'(a)') '!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!  '
      call write_sph_mhd_control_data(id_monitor, MHD_ctl3, sgs_ctl3,   &
     &    tracer_ctls3, viz_ctls3,  zm_ctls3, c_buf1)
!
      stop '***** program finished *****'
!
      end program kemorin_control_SGS_MHD_check
