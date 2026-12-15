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
      use m_constants
      use t_spheric_parameter
      use t_const_spherical_grid
      use t_read_control_elements
      use t_ctl_data_4_sphere_model
!
      use set_ctl_4_shell_grids
      use const_sph_radial_grid
      use write_control_elements
      use ctl_data_sphere_mdl_IO_wrap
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
      type(buffer_for_control) :: c_buf1
!
!
      call init_buffer_for_control(id_ctl, control_file,                &
     &                             izero, c_buf1)
      call write_read_ctl_file_message                                  &
     &                           (hd_sph_def, iminus, c_buf1%level,     &
     &                            c_buf1%file_name, c_buf1%error_file)
      if(c_buf1%error_file) stop "Missing control file"
!
      call read_ctl_file_shell_define(c_buf1%id_file, control_file,     &
     &                                hd_sph_def, spctl1)
      call write_control_shell_define(c_buf1%id_file, new_file, spctl1)
!
      call set_ctl_radius_4_shell                                       &
     &   (spctl1, sph1%sph_params, sph1%sph_rtp, sph1%sph_rj,           &
     &    gen_sph1%added_radial_grp, gen_sph1%s3d_radius, ierr)
      call output_set_radial_grid                                       &
     &   (sph1%sph_params, sph1%sph_rtp, gen_sph1%s3d_radius)
!
!
      end program sph_radial_grid
