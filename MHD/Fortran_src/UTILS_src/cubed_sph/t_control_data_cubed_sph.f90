!>@file   t_control_data_cubed_sph.f90
!!        module t_control_data_cubed_sph
!!
!!@author H. Matsui
!!@date Programmed in Apr., 2006
!!
!>@brief  Control block for cubed sphere construction
!!
!!@verbatim
!!      subroutine read_control_4_shell(cubed_sph_c)
!!      subroutine dealloc_control_data_cubed_sph(cubed_sph_c)
!!        type(control_data_cubed_sph), intent(inout) :: cubed_sph_c
!!@endverbatim
!
      module t_control_data_cubed_sph
!
      use m_precision
      use m_constants
!
      use skip_comment_f
      use t_read_control_elements
      use t_ctl_data_cubed_sphere_def
      use t_ctl_data_cubed_sph_grps
      use t_ctl_data_shell_coarsing
!
      implicit none
!
      integer(kind = kint), parameter, private :: ctl_file_code = 11
      character(len=kchara), parameter, private                         &
     &                                 :: name_ctl_shell = 'ctl_shell'
!
      type control_data_cubed_sph
        type(cubed_sph_define_ctl) :: cbs_def_c
        type(cubed_sph_groups_ctl) :: cbs_grps_c
        type(cubed_sph_coarsing_ctl) :: coarsing_c
!
        integer (kind=kint) :: i_shell_ctl = 0
      end type control_data_cubed_sph
!
!   Top level
!
      character(len=kchara), parameter, private                         &
     &             :: hd_shell_ctl = 'make_shell'
      character(len=kchara), parameter, private                         &
     &             :: hd_num_level_coarse ='sp_r_coarse_ratio'
!
!   2nd level for make_shell
!
      character(len=kchara), parameter, private                         &
     &             :: hd_cubed_sph_def = 'cubed_sphere_def'
      character(len=kchara), parameter, private                         &
     &             :: hd_boundaries =   'boundaries_ctl'
      character(len=kchara), parameter, private                         &
     &             :: hd_coarse_shell = 'coarse_shell_ctl'
!
      private :: read_control_data_4_shell
      private :: read_ctl_data_cube_sph_grps
      private :: init_control_data_4_shell
!
!   --------------------------------------------------------------------
!
      contains
!
!   --------------------------------------------------------------------
!
      subroutine read_control_4_shell(cubed_sph_c)
!
      type(control_data_cubed_sph), intent(inout) :: cubed_sph_c
!
      type(buffer_for_control) :: c_buf1
!
!
      call init_control_data_4_shell(cubed_sph_c)
      call init_buffer_for_control(ctl_file_code, name_ctl_shell,       &
     &                             izero, c_buf1)
      open(c_buf1%id_file, file=c_buf1%file_name)
!
      do
        call load_one_line_from_control                                 &
     &     (c_buf1%id_file, hd_shell_ctl, c_buf1)
        if(c_buf1%iend .gt. 0) exit
!
        call read_control_data_4_shell(hd_shell_ctl,                    &
     &                                 cubed_sph_c, c_buf1)
        if(cubed_sph_c%i_shell_ctl .gt. 0) exit
      end do
!
      close(c_buf1%id_file)
      if(c_buf1%iend .gt. 0) stop 'read control file error'
!
      end subroutine read_control_4_shell
!
!   --------------------------------------------------------------------
!
      subroutine dealloc_control_data_cubed_sph(cubed_sph_c)
!
      type(control_data_cubed_sph), intent(inout) :: cubed_sph_c
!
!
      call dealloc_ctl_data_cubed_sph_def(cubed_sph_c%cbs_def_c)
      call dealloc_ctl_data_cube_sph_grps(cubed_sph_c%cbs_grps_c)
!
      call dealloc_ctl_coarse_shell(cubed_sph_c%coarsing_c)
!
!
      end subroutine dealloc_control_data_cubed_sph
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine read_control_data_4_shell(hd_block,                    &
     &                                     cubed_sph_c, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(control_data_cubed_sph), intent(inout) :: cubed_sph_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(cubed_sph_c%i_shell_ctl .gt. 0) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_ctl_data_cubed_sph_def(hd_cubed_sph_def,              &
     &                                   cubed_sph_c%cbs_def_c, c_buf)
        call read_ctl_data_cube_sph_grps(hd_boundaries,                 &
     &                                   cubed_sph_c%cbs_grps_c, c_buf)
        call read_ctl_data_coarse_shell(hd_coarse_shell,                &
     &                                  cubed_sph_c%coarsing_c, c_buf)
      end do
      cubed_sph_c%i_shell_ctl = 1
!
      end subroutine read_control_data_4_shell
!
!   --------------------------------------------------------------------
!
      subroutine write_control_data_4_shell(cubed_sph_c, c_buf)
!
      type(control_data_cubed_sph), intent(in) :: cubed_sph_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call write_ctl_data_cubed_sph_def(cubed_sph_c%cbs_def_c, c_buf)
      call write_ctl_data_cube_sph_grps(cubed_sph_c%cbs_grps_c, c_buf)
      call write_ctl_data_coarse_shell(cubed_sph_c%coarsing_c, c_buf)
!
      end subroutine write_control_data_4_shell
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine init_control_data_4_shell(cubed_sph_c)
!
      type(control_data_cubed_sph), intent(inout) :: cubed_sph_c
!
      call init_ctl_data_cubed_sph_def(hd_cubed_sph_def,                &
     &                                 cubed_sph_c%cbs_def_c)
      call init_ctl_data_cube_sph_grps(hd_boundaries,                   &
     &                                 cubed_sph_c%cbs_grps_c)
      call init_ctl_coarse_shell(hd_coarse_shell,                       &
     &                           cubed_sph_c%coarsing_c)
!
      end subroutine init_control_data_4_shell
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      end module t_control_data_cubed_sph
