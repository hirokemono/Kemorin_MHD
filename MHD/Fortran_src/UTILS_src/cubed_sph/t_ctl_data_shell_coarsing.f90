!>@file   t_ctl_data_shell_coarsing.f90
!!        module t_ctl_data_shell_coarsing
!!
!!@author H. Matsui
!!@date Programmed in Apr., 2006
!!
!>@brief  Control block for cubed sphere construction
!!
!!@verbatim
!!      subroutine dealloc_ctl_coarse_shell(coarsing_c)
!!        type(cubed_sph_coarsing_ctl), intent(inout) :: coarsing_c
!!      subroutine init_ctl_4_coarse_shell(hd_block, coarsing_c)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(cubed_sph_coarsing_ctl), intent(inout) :: coarsing_c
!!      subroutine read_ctl_data_coarse_shell(hd_block,                 &
!!     &                                      coarsing_c, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(cubed_sph_coarsing_ctl), intent(inout) :: coarsing_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_ctl_data_coarse_shell(coarsing_c, c_buf)
!!        type(cubed_sph_coarsing_ctl), intent(in) :: coarsing_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
!
      module t_ctl_data_shell_coarsing
!
      use m_precision
      use m_constants
!
      use skip_comment_f
      use t_read_control_elements
      use t_control_array_integer2
!
      implicit none
!
!
      type cubed_sph_coarsing_ctl
        character(len = kchara) :: block_name = 'coarse_shell_ctl'
!>       Structure for coarsing level
!!@n      sph_coarsing_ctl%int1: Coarsing level for radial direction
!!@n      sph_coarsing_ctl%int2: Coarsing level on sphere
        type(ctl_array_i2) :: sph_coarsing_ctl
!
        logical :: flag_coarse_shell = .FALSE.
      end type cubed_sph_coarsing_ctl
!
      character(len=kchara), parameter, private                         &
     &             :: hd_num_level_coarse ='sp_r_coarse_ratio'
!
!   --------------------------------------------------------------------
!
      contains
!
!   --------------------------------------------------------------------
!
      subroutine dealloc_ctl_coarse_shell(coarsing_c)
!
      type(cubed_sph_coarsing_ctl), intent(inout) :: coarsing_c
!
!
      call dealloc_control_array_i2(coarsing_c%sph_coarsing_ctl)
      coarsing_c%flag_coarse_shell = .FALSE.
!
      end subroutine dealloc_ctl_coarse_shell
!
!   --------------------------------------------------------------------
!
      subroutine init_ctl_coarse_shell(hd_block, coarsing_c)
!
      character(len=kchara), intent(in) :: hd_block
      type(cubed_sph_coarsing_ctl), intent(inout) :: coarsing_c
!
!
      coarsing_c%block_name = hd_block
      call init_int2_ctl_array_label(hd_num_level_coarse,               &
     &                               coarsing_c%sph_coarsing_ctl)
!
      end subroutine init_ctl_coarse_shell
!
!   --------------------------------------------------------------------
!
      subroutine read_ctl_data_coarse_shell(hd_block,                   &
     &                                      coarsing_c, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(cubed_sph_coarsing_ctl), intent(inout) :: coarsing_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(coarsing_c%flag_coarse_shell) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_array_i2(c_buf%id_file, hd_num_level_coarse,  &
     &                             coarsing_c%sph_coarsing_ctl, c_buf)
      end do
      coarsing_c%flag_coarse_shell = .TRUE.
!
      end subroutine read_ctl_data_coarse_shell
!
!   --------------------------------------------------------------------
!
      subroutine write_ctl_data_coarse_shell(coarsing_c, c_buf)
!
      use write_control_elements
!
      type(cubed_sph_coarsing_ctl), intent(in) :: coarsing_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(coarsing_c%flag_coarse_shell .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       coarsing_c%block_name)
      call write_control_array_i2(c_buf%id_file, c_buf%level,           &
     &                            coarsing_c%sph_coarsing_ctl)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      coarsing_c%block_name)
!
      end subroutine write_ctl_data_coarse_shell
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_shell_coarsing
