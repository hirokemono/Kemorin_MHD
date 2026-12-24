!>@file   t_ctl_data_4_solvers.f90
!!        module t_ctl_data_4_solvers
!!
!!@author H. Matsui
!!@date Programmed in June, 2007
!!
!>@brief  Structure for reading parameters for MGCG
!!
!!@verbatim
!!      subroutine dealloc_CG_solver_param_ctl(CG_ctl)
!!
!!      subroutine init_CG_solver_param_ctl_label(hd_block, CG_ctl)
!!      subroutine read_CG_solver_param_ctl(hd_block, CG_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(solver_control), intent(inout) :: CG_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_CG_solver_param_ctl(CG_ctl, c_buf)
!!        type(solver_control), intent(in) :: CG_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!  parameter for solver 
!!
!!      method_ctl:     Method for CG solver
!!          (CG, BiCGSTAB, GPBiCG, MGCG, GAUSS, JACOBI)
!!      precond_ctl:    Preconditioning for CG solver
!!          (DIAG, SSOR, ILU, Gauss, Jacobi)
!!      itr_ctl:        Maximum iteration
!!      eps_ctl:        Residual ratio
!!      sigma_ctl:      Coefficient for for ILU
!!      sigma_diag_ctl: Coeffisient for SSOR preconditioning
!!
!!!!!!!  setting for Ordering for SMP solver !!!!!!!!!!!!!!!!!!!!!
!!
!!    order_method:  method for ordering
!!                  RCM_DJDS or MC_DJDS
!!    min_color_ctl: minimum num. of color for multi color
!!    mc_color_ctl:  color number for MC ordering
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!!!!!!  setting for MGCG solver !!!!!!!!!!!!!!!!!!!!!
!!
!!   num_multigrid_level_ctl: multigrid level
!!   num_MG_subdomain_ctl  : number of domains for each level
!!   MG_mesh_header_ctl: mesh data for coarse mesh
!!        (MG_mesh_header_ctl.domain#)
!!
!!   MG_coarse_2_fine_tbl_ctl: prolongation data
!!        (MG_coarse_2_fine_tbl_ctl.domain#)
!!   MG_fine_2_coarse_tbl_ctl: restriction table
!!        (MG_fine_2_coarse_tbl_ctl.domain#)
!!
!!   MG_fine_2_coarse_ele_tbl_ctl: element restriction table
!!        (MG_fine_2_coarse_ele_tbl_ctl.domain#)
!!
!!   MG_METHOD_ctl:     Method for Multigrid iteration
!!          (CG, BiCGSTAB, GPBiCG, MGCG, GAUSS, JACOBI)
!!      precond_ctl:    Preconditioning Multigrid iteration
!!          (DIAG, SSOR, ILU, Gauss, Jacobi)
!!    Aviable METHOD  (MG_METHOD_ctl, MG_PRECOND_ctl)
!!        (CG, DIAG),  (CG, SSOR),  (GAUSS, GAUSS), (JACOBI, JACOBI)
!!
!!
!!    maxiter_mid_ctl:     iteration count for mid level
!!    maxiter_coarsest_ctl: iteration count for coarsest level
!!    MG_residual_ctl:      residual level for Multigrid iteration
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!
!!    begin solver_ctl
!!      itr_ctl              1000
!!      eps_ctl              1.0E-4
!!      sigma_ctl               1.0
!!      sigma_diag_ctl          1.0
!!      method_ctl              CG
!!      precond_ctl             SSOR
!!
!!      begin DJDS_solver_ctl
!!        order_method     RCM_DJDS
!!        min_color_ctl    60
!!        mc_color_ctl     100
!!      end DJDS_solver_ctl
!!
!!      begin MGCG_parameter_ctl
!!        ...
!!      end MGCG_parameter_ctl
!!    end solver_ctl
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module t_ctl_data_4_solvers
!
      use m_precision
      use m_machine_parameter
      use t_control_array_character
      use t_control_array_real
      use t_control_array_integer
      use t_ctl_data_DJDS_ordering
      use t_ctl_data_4_Multigrid
!
      implicit  none
!
!>      Structure for CG solver control
      type solver_control
!>        Block name
        character(len=kchara) :: block_name = 'solver_ctl'
!
!>        Structure for maximum iteration counts
        type(read_integer_item) :: itr_ctl
!
!>        Structure for error torrance
        type(read_real_item) :: eps_ctl
!>        Structure for coefficient for SSOR
        type(read_real_item) :: sigma_ctl
!>        Structure for coefficient for diagonal
        type(read_real_item) :: sigma_diag_ctl
!
!>        Structure for method
        type(read_character_item) :: method_ctl
!>        Structure for preconditioning
        type(read_character_item) :: precond_ctl
!
!>        Structure for DJDS solver control
        type(DJDS_control) :: DJDS_ctl
!>        Structure for MGCG control
        type(MGCG_control) :: MG_ctl
!
        integer (kind=kint) :: i_solver_ctl =     0
      end type solver_control
!
!
!  labels for entry groups
!
      character(len=kchara), parameter, private                         &
     &       :: hd_DJDS_params =      'DJDS_solver_ctl'
!
      character(len=kchara), parameter, private                         &
     &       :: hd_Multigrid_params = 'MGCG_parameter_ctl'
!
!   4th level for ICCG
!
      character(len=kchara), parameter, private                         &
     &                              :: hd_itr =        'itr_ctl'
      character(len=kchara), parameter, private                         &
     &                              :: hd_eps =        'eps_ctl'
      character(len=kchara), parameter, private                         &
     &                              :: hd_sigma =      'sigma_ctl'
      character(len=kchara), parameter, private                         &
     &                              :: hd_sigma_diag = 'sigma_diag_ctl'
      character(len=kchara), parameter, private                         &
     &                              :: hd_method =     'method_ctl'
      character(len=kchara), parameter, private                         &
     &                              :: hd_precond =    'precond_ctl'
!
      integer(kind = kint), parameter, private                          &
     &       ::  maxlen = max(len_trim(hd_eps),                         &
     &                        len_trim(hd_sigma),                       &
     &                        len_trim(hd_sigma_diag),                  &
     &                        len_trim(hd_itr),                         &
     &                        len_trim(hd_method),                      &
     &                        len_trim(hd_precond))
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine dealloc_CG_solver_param_ctl(CG_ctl)
!
      type(solver_control), intent(inout) :: CG_ctl
!
!
      call reset_control_DJDS_solver(CG_ctl%DJDS_ctl)
      call dealloc_control_Multigrid(CG_ctl%MG_ctl)
!
      end subroutine dealloc_CG_solver_param_ctl
!
! -----------------------------------------------------------------------
!
      subroutine read_CG_solver_param_ctl(hd_block, CG_ctl, c_buf)
!
      use t_read_control_elements
      use ctl_data_Multigrid_IO
      use skip_comment_f
!
      character(len=kchara), intent(in) :: hd_block
!
      type(solver_control), intent(inout) :: CG_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(CG_ctl%i_solver_ctl .gt. 0) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
!
        call read_control_DJDS_solver                                   &
     &     (c_buf%id_file, hd_DJDS_params, CG_ctl%DJDS_ctl, c_buf)
        call read_control_Multigrid(hd_Multigrid_params,                &
     &                              CG_ctl%MG_ctl, c_buf)
!
        call read_real_ctl_type(c_buf, hd_eps, CG_ctl%eps_ctl)
        call read_real_ctl_type(c_buf, hd_sigma, CG_ctl%sigma_ctl)
        call read_real_ctl_type                                         &
     &     (c_buf, hd_sigma_diag, CG_ctl%sigma_diag_ctl)
!
        call read_integer_ctl_type(c_buf, hd_itr, CG_ctl%itr_ctl)
!
        call read_chara_ctl_type(c_buf, hd_method, CG_ctl%method_ctl)
        call read_chara_ctl_type                                        &
     &     (c_buf, hd_precond, CG_ctl%precond_ctl)
      end do
      CG_ctl%i_solver_ctl = 1
!
      end subroutine read_CG_solver_param_ctl
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine write_CG_solver_param_ctl(CG_ctl, c_buf)
!
      use t_read_control_elements
      use ctl_data_Multigrid_IO
      use write_control_elements
!
      type(solver_control), intent(in) :: CG_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(CG_ctl%i_solver_ctl .le. 0) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       CG_ctl%block_name)
      call write_control_DJDS_solver(c_buf%id_file, hd_DJDS_params,     &
     &                               CG_ctl%DJDS_ctl, c_buf%level)
      call write_control_Multigrid(CG_ctl%MG_ctl, c_buf)
!
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &                         CG_ctl%eps_ctl)
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &                         CG_ctl%sigma_ctl)
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &                         CG_ctl%sigma_diag_ctl)
!
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            CG_ctl%itr_ctl)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          CG_ctl%method_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          CG_ctl%precond_ctl)
!
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      CG_ctl%block_name)
!
      end subroutine write_CG_solver_param_ctl
!
! -----------------------------------------------------------------------
!
      subroutine init_CG_solver_param_ctl_label(hd_block, CG_ctl)
!
      use t_read_control_elements
      use ctl_data_Multigrid_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(solver_control), intent(inout) :: CG_ctl
!
!
      CG_ctl%block_name = hd_block
      call init_ctl_DJDS_solver_label(hd_DJDS_params, CG_ctl%DJDS_ctl)
      call init_Multigrid_ctl_label(hd_Multigrid_params, CG_ctl%MG_ctl)
!
        call init_real_ctl_item_label(hd_eps, CG_ctl%eps_ctl)
        call init_real_ctl_item_label(hd_sigma, CG_ctl%sigma_ctl)
        call init_real_ctl_item_label                                   &
     &    (hd_sigma_diag, CG_ctl%sigma_diag_ctl)
!
        call init_int_ctl_item_label(hd_itr, CG_ctl%itr_ctl)
!
        call init_chara_ctl_item_label(hd_method, CG_ctl%method_ctl)
        call init_chara_ctl_item_label                                  &
     &     (hd_precond, CG_ctl%precond_ctl)
!
      end subroutine init_CG_solver_param_ctl_label
!
! -----------------------------------------------------------------------
!
      end module t_ctl_data_4_solvers
