!>@file   t_ctl_data_dx_solver.f90
!!@brief  module t_ctl_data_dx_solver
!!
!!@author  H. Matsui
!!@date Programmed in May. 2006
!
!>@brief control data for 3D filter functions
!!
!!@verbatim
!!      subroutine reset_dx_solver_param_ctl(dx_fil_ctl)
!!      subroutine init_dx_solver_param_ctl(hd_block, dx_fil_ctl)
!!      subroutine bcast_dx_solver_param_ctl(dx_fil_ctl)
!!        character(len = kchara), intent(in) :: hd_block
!!        type(ctl_data_dx_solver), intent(inout) :: dx_fil_ctl
!!      subroutine read_dx_solver_param_ctl(hd_block, dx_fil_ctl, c_buf)
!!        type(ctl_data_dx_solver), intent(inout) :: dx_fil_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_dx_solver_param_ctl(dx_fil_ctl, c_buf)
!!        type(ctl_data_dx_solver), intent(in) :: dx_fil_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
      module t_ctl_data_dx_solver
!
      use m_precision
!
      use m_machine_parameter
      use t_read_control_elements
      use t_control_array_character
      use t_control_array_real
      use t_control_array_integer
      use skip_comment_f
!
      implicit  none
!
!
      type ctl_data_dx_solver
        character(len=kchara) :: block_name = 'esize_solver_control'
!
        type(read_character_item) :: method_esize_ctl
        type(read_character_item) :: precond_esize_ctl
        type(read_integer_item) :: itr_esize_ctl
        type(read_real_item) :: eps_esize_ctl
        type(read_real_item) :: sigma_esize_ctl
        type(read_real_item) :: sigma_diag_esize_ctl
!
        logical :: flag_esize_solver_ctl = .FALSE.
      end type ctl_data_dx_solver
!
      character(len=kchara), parameter, private                         &
     &         :: hd_method_esize =     'method_ctl'
      character(len=kchara), parameter, private                         &
     &         :: hd_precond_esize =    'precond_ctl'
      character(len=kchara), parameter, private                         &
     &         :: hd_itr_esize =        'itr_ctl'
      character(len=kchara), parameter, private                         &
     &         :: hd_eps_esize =        'eps_ctl'
      character(len=kchara), parameter, private                         &
     &         :: hd_sigma_esize =      'sigma_ctl'
      character(len=kchara), parameter, private                         &
     &         :: hd_sigma_diag_esize = 'sigma_diag_ctl'
!
      integer(kind = kint), parameter, private                          &
     &         :: maxlen = max(len_trim(hd_method_esize),               &
     &                         len_trim(hd_precond_esize),              &
     &                         len_trim(hd_eps_esize),                  &
     &                         len_trim(hd_sigma_esize),                &
     &                         len_trim(hd_sigma_diag_esize),           &
     &                         len_trim(hd_itr_esize))
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine reset_dx_solver_param_ctl(dx_fil_ctl)
!
      type(ctl_data_dx_solver), intent(inout) :: dx_fil_ctl
!
!
      dx_fil_ctl%method_esize_ctl%iflag =     0
      dx_fil_ctl%precond_esize_ctl%iflag =    0
      dx_fil_ctl%itr_esize_ctl%iflag =        0
      dx_fil_ctl%eps_esize_ctl%iflag =        0
      dx_fil_ctl%sigma_esize_ctl%iflag =      0
      dx_fil_ctl%sigma_diag_esize_ctl%iflag = 0
!
      dx_fil_ctl%flag_esize_solver_ctl = .FALSE.
!
      end subroutine reset_dx_solver_param_ctl
!
!   --------------------------------------------------------------------
!
      subroutine bcast_dx_solver_param_ctl(dx_fil_ctl)
!
      use calypso_mpi
      use calypso_mpi_logical
      use calypso_mpi_char
      use bcast_control_arrays
      use transfer_to_long_integers
!
      type(ctl_data_dx_solver), intent(inout) :: dx_fil_ctl
!
!
      call bcast_ctl_type_c1(dx_fil_ctl%method_esize_ctl)
      call bcast_ctl_type_c1(dx_fil_ctl%precond_esize_ctl)
!
      call bcast_ctl_type_r1(dx_fil_ctl%eps_esize_ctl)
      call bcast_ctl_type_r1(dx_fil_ctl%sigma_esize_ctl)
      call bcast_ctl_type_r1(dx_fil_ctl%sigma_diag_esize_ctl)
!
      call bcast_ctl_type_i1(dx_fil_ctl%itr_esize_ctl)
!
      call calypso_mpi_bcast_one_logical                                &
     &   (dx_fil_ctl%flag_esize_solver_ctl, 0)
      call calypso_mpi_bcast_character(dx_fil_ctl%block_name,           &
     &                                 cast_long(kchara), 0)
!
      end subroutine bcast_dx_solver_param_ctl
!
!  ---------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine init_dx_solver_param_ctl(hd_block, dx_fil_ctl)
!
      character(len = kchara), intent(in) :: hd_block
      type(ctl_data_dx_solver), intent(inout) :: dx_fil_ctl
!
!
      dx_fil_ctl%block_name = hd_block
      call init_chara_ctl_item_label(hd_method_esize,                   &
     &                               dx_fil_ctl%method_esize_ctl)
      call init_chara_ctl_item_label(hd_precond_esize,                  &
     &                               dx_fil_ctl%precond_esize_ctl)
!
      call init_real_ctl_item_label(hd_eps_esize,                       &
     &                              dx_fil_ctl%eps_esize_ctl)
      call init_real_ctl_item_label(hd_sigma_esize,                     &
     &                              dx_fil_ctl%sigma_esize_ctl)
      call init_real_ctl_item_label(hd_sigma_diag_esize,                &
     &                              dx_fil_ctl%sigma_diag_esize_ctl)
!
      call init_int_ctl_item_label(hd_itr_esize,                        &
     &                             dx_fil_ctl%itr_esize_ctl)
!
      end subroutine init_dx_solver_param_ctl
!
!   --------------------------------------------------------------------
!
      subroutine read_dx_solver_param_ctl(hd_block, dx_fil_ctl, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(ctl_data_dx_solver), intent(inout) :: dx_fil_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(dx_fil_ctl%flag_esize_solver_ctl) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
!
        call read_chara_ctl_type                                        &
     &     (c_buf, hd_method_esize, dx_fil_ctl%method_esize_ctl)
        call read_chara_ctl_type                                        &
     &     (c_buf, hd_precond_esize, dx_fil_ctl%precond_esize_ctl)
!
        call read_real_ctl_type                                         &
     &     (c_buf, hd_eps_esize, dx_fil_ctl%eps_esize_ctl)
        call read_real_ctl_type                                         &
     &     (c_buf, hd_sigma_esize, dx_fil_ctl%sigma_esize_ctl)
        call read_real_ctl_type(c_buf, hd_sigma_diag_esize,             &
     &      dx_fil_ctl%sigma_diag_esize_ctl)
!
        call read_integer_ctl_type                                      &
     &     (c_buf, hd_itr_esize, dx_fil_ctl%itr_esize_ctl)
      end do
      dx_fil_ctl%flag_esize_solver_ctl = .FALSE.
!
      end subroutine read_dx_solver_param_ctl
!
!   --------------------------------------------------------------------
!
      subroutine write_dx_solver_param_ctl(dx_fil_ctl, c_buf)
!
      use write_control_elements
!
      type(ctl_data_dx_solver), intent(in) :: dx_fil_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(dx_fil_ctl%flag_esize_solver_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       dx_fil_ctl%block_name)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    dx_fil_ctl%method_esize_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    dx_fil_ctl%precond_esize_ctl)
!
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &    dx_fil_ctl%eps_esize_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &    dx_fil_ctl%itr_esize_ctl)
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &    dx_fil_ctl%sigma_esize_ctl)
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &    dx_fil_ctl%sigma_diag_esize_ctl)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      dx_fil_ctl%block_name)
!
      end subroutine write_dx_solver_param_ctl
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_dx_solver
