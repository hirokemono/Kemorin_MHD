!>@file   sph_radial_grid.f90
!!@brief  module sph_radial_grid
!!
!!@author H. Matsui
!!@date Programmed in Dec., 2026
!
!> @brief Test program of radial grid
!!
!!@verbatim
!! ----------------------------------------------------------------------
!!     Control file
!! ----------------------------------------------------------------------
!!  begin num_grid_sph
!!! ----------------------------------------------------------------
!!!   sph_coef_type_ctl:  grid type for spherical harmonics data
!!!         no_pole:      Coefficients on spherical shell only
!!!         with_center:  Add center
!!!   sph_grid_type_ctl:  grid type for mesh data
!!!         no_pole:      Gaussian points only
!!!         with_pole:    Add pole grids
!!!         with_center:  Add center
!!!   radial_grid_type_ctl:  Definition for radial grid   
!!!         explicit:        Set each radial grid explicitly
!!!         Chebyshev:       Set Chebyshev collocation points
!!!         equi_distance:   Set equi-diatance grid
!!! ----------------------------------------------------------------
!!
!!  begin num_grid_sph
!!    radial_grid_type_ctl   explicit
!!    array r_layer
!!      r_layer    1  0.3584615384615
!!      r_layer    2  0.5384615384615     ICB
!!      r_layer    3  1.038461538462      Mid
!!      r_layer    4  1.538461538462      CMB
!!    end array r_layer
!!
!!    radial_grid_type_ctl   Chebyshev
!!    num_fluid_grid_ctl      10
!!    increment_of_chebyshev   2
!!
!!    fluid_core_size_ctl   0.35
!!    ICB_to_CMB_ratio_ctl  1.0
!!    Min_radius_ctl      0.0
!!    ICB_radius_ctl      0.5384615384615
!!    CMB_radius_ctl      1.538461538462
!!    Max_radius_ctl      2.0
!!  end num_grid_sph
!!
!!   radial_grid_type_ctl:  Definition for radial grid   
!!         explicit:        Set each radial grid explicitly
!!         Chebyshev:       Set Chebyshev collocation points
!!         equi_distance:   Set equi-diatance grid
!!
!!   num_fluid_grid_ctl:    Number of radial grids
!!   fluid_core_size_ctl    Size of fluid shell
!!   ICB_to_CMB_ratio_ctl   Aspect ratio (r_o / r_i)
!! ----------------------------------------------------------------------
!!@endverbatim
      program sph_radial_grid
!
      use iso_c_binding
!
      use m_precision
      use t_spheric_parameter
      use t_const_spherical_grid
      use t_read_control_elements
      use t_ctl_data_4_sphere_model
!
      use set_ctl_4_shell_grids
      use const_sph_radial_grid
      use write_control_elements
      use ctl_data_sphere_model_IO
      use control_file_IO_wrapper
!      use select_control_block_IO
!
      implicit none
!
      integer(kind = kint), parameter :: id_ctl = 11
      character(len = kchara) :: control_file = 'control_radial_grid'
      character(len = kchara) :: new_file =     'ctl_out'
!
      character(len=kchara), parameter                                  &
     &                     :: hd_sph_def = 'shell_define_ctl'
!
      type(sph_grids) :: sph1
      type(construct_spherical_grid) :: gen_sph1
      type(sphere_data_control), target :: spctl1
!
      integer(kind = kint) :: ierr = 0
      logical :: error_file = .FALSE.
      type(buffer_for_control) :: c_buf1
!
!
      error_file = .FALSE.
      c_buf1%level = 0
!
      call write_one_ctl_file_message(hd_sph_def, c_buf1%level,         &
     &                                control_file, error_file)
      if(error_file) stop "Missing control file"
!
!      call select_read_control_block(id_ctl, hd_sph_def, control_file, &
!     &                               c_loc(spctl1), c_buf1, error_file,&
!     &                               read_control_shell_items_c,       &
!     &                               init_shell_define_ctl_c,          &
!     &                               set_sphere_data_ctl_flag_c,       &
!     &                               exit_sphere_data_ctl_flag_c)
      call read_control_file(id_ctl, control_file,                      &
     &                       hd_sph_def, c_loc(spctl1),                 &
     &                       read_control_shell_items_c,                &
     &                       init_shell_define_ctl_c,                   &
     &                       set_sphere_data_ctl_flag_c,                &
     &                       exit_sphere_data_ctl_flag_c)
!      call read_control_file_grid_test(id_ctl, control_file,           &
!     &                                 spctl1, c_buf1)
!
!     call select_write_control_block(id_ctl, hd_sph_def, new_file,     &
!    &                                c_loc(spctl1), c_buf1,            &
!    &                                write_control_shell_define_c)
      call write_control_file(id_ctl, new_file, c_loc(spctl1),          &
     &                        write_control_shell_define_c)
!      call write_control_file_grid_test(id_ctl, new_file,              &
!     &                                  spctl1, c_buf1)
!
!
      call set_ctl_radius_4_shell                                       &
     &   (spctl1, sph1%sph_params, sph1%sph_rtp, sph1%sph_rj,           &
     &    gen_sph1%added_radial_grp, gen_sph1%s3d_radius, ierr)
      call output_set_radial_grid                                       &
     &   (sph1%sph_params, sph1%sph_rtp, gen_sph1%s3d_radius)
!
!
! ----------------------------------------------------------------------
!
      contains
!
! ----------------------------------------------------------------------
!
      subroutine read_control_file_grid_test(id_control, file_name,     &
     &                                       spctl, c_buf)
!
      use ctl_data_sphere_model_IO
      use control_block_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
!
      type(sphere_data_control), intent(inout), target :: spctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      call init_shell_define_ctl_c(hd_sph_def, c_loc(spctl))
!
      open(id_control, file = file_name, status='old')
      do
        write(*,*) 'Old old old!!'
        call load_one_line_from_control                                 &
     &     (id_control, hd_sph_def, c_buf)
        if(c_buf%iend .gt. 0) exit
!
        call read_control_block_loop(id_control, hd_sph_def,            &
     &                               c_loc(spctl), c_buf,               &
     &                               read_control_shell_items_c,        &
     &                               set_sphere_data_ctl_flag_c,        &
     &                               exit_sphere_data_ctl_flag_c)
!
        if(spctl%flag_shell_def) exit
      end do
      close(id_control)
      c_buf%level = c_buf%level - 1
!
      end subroutine read_control_file_grid_test
!
! ----------------------------------------------------------------------
!
      subroutine write_control_file_grid_test(id_control, file_name,    &
     &                                        spctl, c_buf)
!
      use ctl_data_sphere_model_IO
      use control_block_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: file_name
!
      type(sphere_data_control), intent(in), target :: spctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      c_buf%level = 0
      open(id_control, file = file_name)
      call write_control_shell_define(id_control, spctl, c_buf%level)
      close(id_control)
!
      end subroutine write_control_file_grid_test
!
! ----------------------------------------------------------------------
!
      end program sph_radial_grid
