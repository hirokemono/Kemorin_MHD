!>@file   t_ctl_data_4_fem_int_pts.f90
!!        module t_ctl_data_4_fem_int_pts
!!
!!@author H. Matsui
!!@date Programmed by H. Matsui in 2002
!!@n    Mmodified by H. Matsui in March, 2006
!!
!> @brief REad integration points for FEM
!!
!!@verbatim
!!      subroutine init_fem_int_points_ctl_label(hd_block, fint_ctl)
!!      subroutine read_control_fem_int_points(hd_block,                &
!!     &                                       fint_ctl, c_buf)
!!        type(fem_intergration_control), intent(inout) :: fint_ctl
!!      subroutine write_control_fem_int_points(fint_ctl, level)
!!        type(fem_intergration_control), intent(in) :: fint_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine reset_control_fem_int_points(fint_ctl)
!!        type(fem_intergration_control), intent(inout) :: fint_ctl
!! ----------------------------------------------------------------------
!!
!!    begin intg_point_num_ctl
!!       integrate_points_ctl     2
!!
!!       intg_point_poisson_ctl   2
!!       intg_point_t_evo_ctl     2
!!    end intg_point_num_ctl
!!
!! ----------------------------------------------------------------------
!!@endverbatim
!
      module t_ctl_data_4_fem_int_pts
!
      use m_precision
      use m_machine_parameter
      use t_control_array_integer
!
      implicit  none
!
!
      type fem_intergration_control
!>        Block name
        character(len=kchara) :: block_name = 'MHD_control'
!
!>        Structure for read # of integration points
        type(read_integer_item)  :: integration_points_ctl
!
!>        Structure for read # of integration points for Poisson eq.
        type(read_integer_item) :: intg_point_poisson_ctl
!>        Structure for read # of integration points for time integration
        type(read_integer_item) :: intg_point_t_evo_ctl
!
        logical :: flag_int_points = .FALSE.
      end type fem_intergration_control
!
!    4th level for integeration
!
      character(len=kchara), parameter, private                         &
     &         :: hd_intgration_points =  'integration_points_ctl'
      character(len=kchara), parameter, private                         &
     &         :: hd_intg_point_poisson = 'intg_point_poisson_ctl'
      character(len=kchara), parameter, private                         &
     &         :: hd_intg_point_t_evo =   'intg_point_t_evo_ctl'
!
      integer(kind = kint), parameter, private                          &
     &         :: maxlen = max(len_trim(hd_intgration_points),          &
     &                         len_trim(hd_intg_point_poisson),         &
     &                         len_trim(hd_intg_point_t_evo))
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_control_fem_int_points(hd_block,                  &
     &                                       fint_ctl, c_buf)
!
      use t_read_control_elements
      use skip_comment_f
!
      character(len=kchara), intent(in) :: hd_block
!
      type(fem_intergration_control), intent(inout) :: fint_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(fint_ctl%flag_int_points) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_integer_ctl_type(c_buf, hd_intgration_points,         &
     &      fint_ctl%integration_points_ctl)
        call read_integer_ctl_type(c_buf, hd_intg_point_poisson,        &
     &      fint_ctl%intg_point_poisson_ctl)
        call read_integer_ctl_type(c_buf, hd_intg_point_t_evo,          &
     &      fint_ctl%intg_point_t_evo_ctl)
      end do
      fint_ctl%flag_int_points = .FALSE.
!
      end subroutine read_control_fem_int_points
!
!   --------------------------------------------------------------------
!
      subroutine write_control_fem_int_points(fint_ctl, c_buf)
!
      use t_read_control_elements
      use write_control_elements
!
      type(fem_intergration_control), intent(in) :: fint_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(fint_ctl%flag_int_points .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       fint_ctl%block_name)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            fint_ctl%integration_points_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            fint_ctl%intg_point_poisson_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            fint_ctl%intg_point_t_evo_ctl)
!
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      fint_ctl%block_name)
!
      end subroutine write_control_fem_int_points
!
!   --------------------------------------------------------------------
!
      subroutine init_fem_int_points_ctl_label(hd_block, fint_ctl)
!
      character(len=kchara), intent(in) :: hd_block
      type(fem_intergration_control), intent(inout) :: fint_ctl
!
!
      fint_ctl%block_name = hd_block
      call init_int_ctl_item_label(hd_intgration_points,                &
     &    fint_ctl%integration_points_ctl)
      call init_int_ctl_item_label(hd_intg_point_poisson,               &
     &    fint_ctl%intg_point_poisson_ctl)
      call init_int_ctl_item_label(hd_intg_point_t_evo,                 &
     &    fint_ctl%intg_point_t_evo_ctl)
!
      end subroutine init_fem_int_points_ctl_label
!
!   --------------------------------------------------------------------
!
      subroutine reset_control_fem_int_points(fint_ctl)
!
      type(fem_intergration_control), intent(inout) :: fint_ctl
!
!
      fint_ctl%integration_points_ctl%iflag = 0
      fint_ctl%intg_point_poisson_ctl%iflag = 0
      fint_ctl%intg_point_t_evo_ctl%iflag = 0
!
      fint_ctl%flag_int_points = .FALSE.
!
      end subroutine reset_control_fem_int_points
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_4_fem_int_pts
