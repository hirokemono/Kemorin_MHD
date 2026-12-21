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
      use m_machine_parameter
!
      use t_ctl_data_MHD
      use t_ctl_data_SGS_MHD
      use t_control_data_tracers
      use t_control_data_dynamo_vizs
      use write_control_elements
!
      implicit none
!
!>      File name for control file
      character(len=kchara) :: MHD_ctl_name
!
      type(mhd_simulation_control) :: MHD_ctl3
!>        Structures for SGS controls
      type(SGS_SPH_MHD_addition_ctl) :: sMHD_add_ctl3
!
      type(buffer_for_control) :: c_buf1
      integer(kind=kint), parameter :: id_control_MHD = 11
!
!  Turn off debug flags
      call set_simple_debug_flag(.FALSE.)
!
!  Check commang line argmuents
      if(command_argument_count() .le. 0) then
        write(*,*) 'check_control_mhd CONTROL_FILE_NAME'
        stop
      end if
      call get_command_argument(1, MHD_ctl_name)
!
      call init_buffer_for_control(id_control_MHD, MHD_ctl_name,        &
     &                             izero, c_buf1)
      call read_control_4_sph_SGS_MHD(MHD_ctl3, sMHD_add_ctl3, c_buf1)
      if(c_buf1%error_file) stop 'Missing control file'
      if(c_buf1%iend .gt. 0) stop 'Error in control file'
!
!
      call init_buffer_for_control(id_monitor, MHD_ctl_name,            &
     &                             izero, c_buf1)
      write(id_monitor,'(a)') '!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!  '
      write(id_monitor,'(a)') '!  Checked control data'
      write(id_monitor,'(a)') '!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!  '
      call write_sph_sgs_mhd_control_data(MHD_ctl3, sMHD_add_ctl3,      &
     &                                    c_buf1)
!
      stop '***** program finished *****'
!
      end program kemorin_control_SGS_MHD_check
