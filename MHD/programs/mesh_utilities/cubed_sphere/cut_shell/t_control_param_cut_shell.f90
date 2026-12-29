!>@file   t_control_param_cut_shell.f90
!!@brief  module t_control_param_cut_shell
!!
!!@author H. Matsui
!!@date Programmed in Oct., 2007
!
!> @brief Set control data structure to cut spherical shell FEM mesh
!!
!!@verbatim
!!      subroutine set_control_cut_shell(cutshell_ctl, cutshell_param,  &
!!     &          original_mesh_file, modified_mesh_file)
!!        type(ctl_data_cutshell), intent(in)  :: cutshell_ctl
!!        type(cutshell_type_param), intent(inout) :: cutshell_param
!!        type(field_IO_params), intent(inout) ::  original_mesh_file
!!        type(field_IO_params), intent(inout) ::  modified_mesh_file
!!@endverbatim
!
      module t_control_param_cut_shell
!
      use m_precision
!
      implicit none
!
      character (len = kchara), parameter, private                      &
     &         :: cf_hemisphere1 = 'hemisphere'
      character (len = kchara), parameter, private                      &
     &         :: cf_hemisphere2 = 'hemi'
      character (len = kchara), parameter, private                      &
     &         :: cf_cutshell =    'cut_shell'
      character (len = kchara), parameter, private                      &
     &         :: cf_sph_shell =   'spherical_shell'
      character (len = kchara), parameter, private                      &
     &         :: cf_hemi_shell =  'hemispherical_shell'
!
      integer(kind = kint), parameter :: id_hemisphere = 1
      integer(kind = kint), parameter :: id_cutshell =   2
      integer(kind = kint), parameter :: id_sph_shell =  3
      integer(kind = kint), parameter :: id_hemi_shell = 4

      type cutshell_type_param
        integer(kind = kint) :: iflag_reduce_type = id_cutshell
      end type cutshell_type_param
!
      private :: set_control_cutshell_type
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine set_control_cut_shell(cutshell_ctl, cutshell_param,    &
     &         original_mesh_file, modified_mesh_file)
!
      use m_default_file_prefix
      use t_control_data_4_cutshell
      use const_cutshell_mesh
      use set_control_platform_item
      use skip_comment_f
!
      type(ctl_data_cutshell), intent(in)  :: cutshell_ctl
      type(cutshell_type_param), intent(inout) :: cutshell_param
      type(field_IO_params), intent(inout) ::  original_mesh_file
      type(field_IO_params), intent(inout) ::  modified_mesh_file
!
!
      call set_control_cutshell_files(cutshell_ctl%cutshell_files_c,    &
     &    original_mesh_file, modified_mesh_file)
      call set_control_cutshell_type(cutshell_ctl%cut_type_c,           &
     &                               cutshell_param)
!
      end subroutine set_control_cut_shell
!
! -----------------------------------------------------------------------
!
      subroutine set_control_cutshell_files(cutshell_files_c,           &
     &          original_mesh_file, modified_mesh_file)
!
      use m_default_file_prefix
      use t_control_data_4_cutshell
      use set_control_platform_item
!
      type(cutshell_files_ctl), intent(in)  :: cutshell_files_c
      type(field_IO_params), intent(inout) ::  original_mesh_file
      type(field_IO_params), intent(inout) ::  modified_mesh_file
!
!
      call set_control_file_def(def_org_mesh_head,                      &
     &    cutshell_files_c%orginal_mesh_head_ctl,                       &
     &    cutshell_files_c%orginal_mesh_fmt_ctl, original_mesh_file)
      call set_control_file_def(def_mesh_file_head,                     &
     &    cutshell_files_c%cutshell_mesh_head_ctl,                      &
     &    cutshell_files_c%cutshell_mesh_fmt_ctl, modified_mesh_file)
!
      end subroutine set_control_cutshell_files
!
! -----------------------------------------------------------------------
!
      subroutine set_control_cutshell_type(cut_type_c, cutshell_param)
!
      use m_default_file_prefix
      use t_control_data_4_cutshell
      use skip_comment_f
!
      type(cutshell_type_ctl), intent(in) ::   cut_type_c
      type(cutshell_type_param), intent(inout) :: cutshell_param
!
      character(len=kchara) :: tmpchara
!
!
      if(cut_type_c%cut_type_ctl%iflag .gt. 0) then
        tmpchara = cut_type_c%cut_type_ctl%charavalue
        if    (  cmp_no_case(tmpchara, cf_hemisphere1)                  &
     &      .or. cmp_no_case(tmpchara, cf_hemisphere2)) then
          cutshell_param%iflag_reduce_type = id_hemisphere
        else if (cmp_no_case(tmpchara, cf_cutshell)) then
          cutshell_param%iflag_reduce_type = id_cutshell
        else if (cmp_no_case(tmpchara, cf_sph_shell)) then
          cutshell_param%iflag_reduce_type = id_sph_shell
        else if (cmp_no_case(tmpchara, cf_hemi_shell)) then
          cutshell_param%iflag_reduce_type = id_hemi_shell
        end if
      end if
!
!
      end subroutine set_control_cutshell_type
!
! -----------------------------------------------------------------------
!
      end module t_control_param_cut_shell
