!>@file   t_ctl_data_filter_esize.f90
!!@brief  module t_ctl_data_filter_esize
!!
!!@author  H. Matsui
!!@date Programmed in May. 2006
!
!>@brief control data for 3D filter functions
!!
!!@verbatim
!!      subroutine reset_element_size_ctl(esize_ctl)
!!      subroutine bcast_element_size_ctl(esize_ctl)
!!        type(ctl_data_filter_esize), intent(inout) :: esize_ctl
!!
!!      subroutine init_element_size_ctl(hd_block, esize_ctl)
!!      subroutine read_element_size_ctl(hd_block, esize_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(ctl_data_filter_esize), intent(inout) :: esize_ctl
!!      type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_element_size_ctl(esize_ctl, c_buf)
!!        type(ctl_data_filter_esize), intent(in) :: esize_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
      module t_ctl_data_filter_esize
!
      use m_precision
!
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_dx_solver
      use t_control_array_character
      use skip_comment_f
!
      implicit  none
!
      type ctl_data_filter_esize
        character(len=kchara) :: block_name = 'element_size_ctl'
!
!>        Structure for solver parameter
        type(ctl_data_dx_solver) :: dx_fil_ctl
!
        type(read_character_item) :: mass_matrix_type_ctl
!
        logical :: flag_deltax_ctl = .FALSE.
      end type ctl_data_filter_esize
!
!
      character(len=kchara), parameter, private                         &
     &         :: hd_mass_matrix_type = 'mass_matrix_type_ctl'
      character(len=kchara), parameter, private                         &
     &         :: hd_esize_solver =     'esize_solver_control'
!
      integer(kind = kint), parameter, private                          &
     &         :: maxlen = len_trim(hd_mass_matrix_type)
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine reset_element_size_ctl(esize_ctl)
!
      type(ctl_data_filter_esize), intent(inout) :: esize_ctl
!
!
      call reset_dx_solver_param_ctl(esize_ctl%dx_fil_ctl)
      esize_ctl%mass_matrix_type_ctl%iflag = 0
      esize_ctl%flag_deltax_ctl = .FALSE.
!
      end subroutine reset_element_size_ctl
!
!   --------------------------------------------------------------------
!
      subroutine bcast_element_size_ctl(esize_ctl)
!
      use calypso_mpi
      use calypso_mpi_logical
      use calypso_mpi_char
      use bcast_control_arrays
      use transfer_to_long_integers
!
      type(ctl_data_filter_esize), intent(inout) :: esize_ctl
!
!
      call bcast_dx_solver_param_ctl(esize_ctl%dx_fil_ctl)
      call bcast_ctl_type_c1(esize_ctl%mass_matrix_type_ctl)
!
      call calypso_mpi_bcast_one_logical                                &
     &   (esize_ctl%flag_deltax_ctl, 0)
      call calypso_mpi_bcast_character(esize_ctl%block_name,            &
     &                                 cast_long(kchara), 0)
!
      end subroutine bcast_element_size_ctl
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine init_element_size_ctl(hd_block, esize_ctl)
!
      character(len=kchara), intent(in) :: hd_block
      type(ctl_data_filter_esize), intent(inout) :: esize_ctl
!
!
      esize_ctl%block_name = hd_block
      call init_dx_solver_param_ctl(hd_esize_solver,                    &
     &                              esize_ctl%dx_fil_ctl)
!
      call init_chara_ctl_item_label(hd_mass_matrix_type,               &
     &                               esize_ctl%mass_matrix_type_ctl)
!
      end subroutine init_element_size_ctl
!
!   --------------------------------------------------------------------
!
      subroutine read_element_size_ctl(hd_block, esize_ctl, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(ctl_data_filter_esize), intent(inout) :: esize_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(esize_ctl%flag_deltax_ctl) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_dx_solver_param_ctl(hd_esize_solver,                  &
     &                                esize_ctl%dx_fil_ctl, c_buf)
!
        call read_chara_ctl_type(c_buf, hd_mass_matrix_type,            &
     &      esize_ctl%mass_matrix_type_ctl)
      end do
      esize_ctl%flag_deltax_ctl = .FALSE.
!
      end subroutine read_element_size_ctl
!
!   --------------------------------------------------------------------
!
      subroutine write_element_size_ctl(esize_ctl, c_buf)
!
      use write_control_elements
!
      type(ctl_data_filter_esize), intent(in) :: esize_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(esize_ctl%flag_deltax_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       esize_ctl%block_name)
!
      call write_dx_solver_param_ctl(esize_ctl%dx_fil_ctl, c_buf)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    esize_ctl%mass_matrix_type_ctl)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      esize_ctl%block_name)
!
      end subroutine write_element_size_ctl
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_filter_esize
