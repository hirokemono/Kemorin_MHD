!>@file   t_control_data_4_cutshell.f90
!!@brief  module t_control_data_4_cutshell
!!
!!@author H. Matsui
!!@date Programmed in Oct., 2007
!
!> @brief Control data structure to cut spherical shell FEM mesh
!!
!!@verbatim
!!      subroutine read_control_file_4_cutshell(cutshell_ctl)
!!        type(ctl_data_cutshell), intent(inout)  :: cutshell_ctl
!!@endverbatim
!
      module t_control_data_4_cutshell
!
      use m_precision
      use m_constants
!
      use t_control_array_character
      use t_read_control_elements
      use skip_comment_f
!
      implicit    none
!
      integer (kind = kint), parameter, private :: id_control_file = 13
!
      type cutshell_files_ctl
        character(len = kchara) :: block_name
        type(read_character_item) :: orginal_mesh_head_ctl
        type(read_character_item) :: orginal_mesh_fmt_ctl
!
        type(read_character_item) :: cutshell_mesh_head_ctl
        type(read_character_item) :: cutshell_mesh_fmt_ctl
!
        logical :: flag_cutshell_files_ctl = .FALSE.
      end type cutshell_files_ctl
!
      type cutshell_type_ctl
        character(len = kchara) :: block_name
        type(read_character_item) :: cut_type_ctl
!
        logical :: flag_cutshell_type = .FALSE.
      end type cutshell_type_ctl
!
      type ctl_data_cutshell
        character(len = kchara) :: block_name
        type(cutshell_files_ctl) :: cutshell_files_c
        type(cutshell_type_ctl) :: cut_type_c
!
        logical :: flag_cutshell_ctl = .FALSE.
      end type ctl_data_cutshell
!
!   Top level
!
      character(len=kchara), parameter :: hd_cutshell_ctl               &
     &                      = 'cutshell_control'
!
!   2nd level for cutshell_ctl
!
      character(len=kchara), parameter :: hd_files_ctl                  &
     &                      = 'file_name_ctl'
      character(len=kchara), parameter :: hd_cutshell_param             &
     &                      = 'cutshell_parameter_ctl'
!
!   3rd level for file_names
!
      character(len=kchara), parameter :: hd_org_f_ctl                  &
     &                      = 'orginal_mesh_head_ctl'
      character(len=kchara), parameter :: hd_org_fmt_ctl                &
     &                      = 'orginal_mesh_format_ctl'
!
      character(len=kchara), parameter :: hd_cutshell_f_ctl             &
     &                      = 'cutted_mesh_head_ctl'
      character(len=kchara), parameter :: hd_cutshell_fmt_ctl           &
     &                      = 'cutted_mesh_format_ctl'
!
!   3rd level for cutshell_parameter_ctl
!
      character(len=kchara), parameter :: hd_cutshell_type              &
     &                      = 'cutshell_type_ctl'
!
      private :: hd_cutshell_ctl, hd_files_ctl, hd_cutshell_param
      private :: hd_org_f_ctl,   hd_cutshell_f_ctl
      private :: hd_org_fmt_ctl, hd_cutshell_fmt_ctl
!
      private :: read_cutshell_control_data
      private :: init_ctl_data_4_cutshell_mesh
      private :: read_ctl_data_4_cutshell_mesh
      private :: init_ctl_data_4_cutshell_type
      private :: read_ctl_data_4_cutshell_type
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_control_file_4_cutshell(control_file_name,        &
     &                                        cutshell_ctl, ierr)
!
      character(len = kchara), intent(in) :: control_file_name
      type(ctl_data_cutshell), intent(inout) :: cutshell_ctl
      integer(kind = kint), intent(inout) :: ierr
!
      type(buffer_for_control) :: c_buf1
!
!
      call init_cutshell_control_data(hd_cutshell_ctl, cutshell_ctl)
      call init_buffer_for_control(id_control_file, control_file_name,  &
     &                             izero, c_buf1)
      open(c_buf1%id_file, file = c_buf1%file_name)
      do
        call load_one_line_from_control                                 &
     &     (c_buf1%id_file, hd_cutshell_ctl, c_buf1)
        if(c_buf1%iend .gt. 0) exit
!
        call read_cutshell_control_data(hd_cutshell_ctl,                &
     &                                  cutshell_ctl, c_buf1)
        if(cutshell_ctl%flag_cutshell_ctl) exit
      end do
      close(c_buf1%id_file)
!
      ierr = c_buf1%iend
!
      end subroutine read_control_file_4_cutshell
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine init_cutshell_control_data(hd_block, cutshell_ctl)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(ctl_data_cutshell), intent(inout)  :: cutshell_ctl
!
!
      cutshell_ctl%block_name = hd_block
      call init_ctl_data_4_cutshell_mesh(hd_files_ctl,                  &
     &                                   cutshell_ctl%cutshell_files_c)
      call init_ctl_data_4_cutshell_type(hd_cutshell_param,             &
     &                                   cutshell_ctl%cut_type_c)
!
      end subroutine init_cutshell_control_data
!
! -----------------------------------------------------------------------
!
      subroutine read_cutshell_control_data(hd_block,                   &
     &                                      cutshell_ctl, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(ctl_data_cutshell), intent(inout)  :: cutshell_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(cutshell_ctl%flag_cutshell_ctl) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_ctl_data_4_cutshell_mesh(hd_files_ctl,                &
     &      cutshell_ctl%cutshell_files_c, c_buf)
        call read_ctl_data_4_cutshell_type(hd_cutshell_param,           &
     &      cutshell_ctl%cut_type_c, c_buf)
      end do
      cutshell_ctl%flag_cutshell_ctl = .TRUE.
!
      end subroutine read_cutshell_control_data
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine init_ctl_data_4_cutshell_mesh(hd_block,                &
     &                                         cutshell_files_c)
!
      character(len=kchara), intent(in) :: hd_block
      type(cutshell_files_ctl), intent(inout)  :: cutshell_files_c
!
!
      cutshell_files_c%block_name = hd_block
      call init_chara_ctl_item_label(hd_org_f_ctl,                      &
     &                         cutshell_files_c%orginal_mesh_head_ctl)
      call init_chara_ctl_item_label(hd_org_fmt_ctl,                    &
     &                         cutshell_files_c%orginal_mesh_fmt_ctl)
      call init_chara_ctl_item_label(hd_cutshell_f_ctl,                 &
     &                         cutshell_files_c%cutshell_mesh_head_ctl)
      call init_chara_ctl_item_label(hd_cutshell_fmt_ctl,               &
     &                         cutshell_files_c%cutshell_mesh_fmt_ctl)
!
      end subroutine init_ctl_data_4_cutshell_mesh
!
! -----------------------------------------------------------------------
!
      subroutine read_ctl_data_4_cutshell_mesh(hd_block,                &
     &                                        cutshell_files_c, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(cutshell_files_ctl), intent(inout)  :: cutshell_files_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(cutshell_files_c%flag_cutshell_files_ctl) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_chara_ctl_type(c_buf, hd_org_f_ctl,                   &
     &                         cutshell_files_c%orginal_mesh_head_ctl)
        call read_chara_ctl_type(c_buf, hd_org_fmt_ctl,                 &
     &                         cutshell_files_c%orginal_mesh_fmt_ctl)
        call read_chara_ctl_type(c_buf, hd_cutshell_f_ctl,              &
     &                         cutshell_files_c%cutshell_mesh_head_ctl)
        call read_chara_ctl_type(c_buf, hd_cutshell_fmt_ctl,            &
     &                         cutshell_files_c%cutshell_mesh_fmt_ctl)
      end do
      cutshell_files_c%flag_cutshell_files_ctl = .TRUE.
!
      end subroutine read_ctl_data_4_cutshell_mesh
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine init_ctl_data_4_cutshell_type(hd_block, cut_type_c)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(cutshell_type_ctl), intent(inout)  :: cut_type_c
!
      cut_type_c%block_name = hd_block
      call init_chara_ctl_item_label(hd_cutshell_type,                  &
     &                               cut_type_c%cut_type_ctl)
!
      end subroutine init_ctl_data_4_cutshell_type
!
! -----------------------------------------------------------------------
!
      subroutine read_ctl_data_4_cutshell_type(hd_block,                &
     &                                         cut_type_c, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(cutshell_type_ctl), intent(inout)  :: cut_type_c
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(cut_type_c%flag_cutshell_type) return
      cut_type_c%block_name = hd_block
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_chara_ctl_type                                        &
     &     (c_buf, hd_cutshell_type, cut_type_c%cut_type_ctl)
      end do
      cut_type_c%flag_cutshell_type = .TRUE.
!
      end subroutine read_ctl_data_4_cutshell_type
!
! -----------------------------------------------------------------------
!
      end module t_control_data_4_cutshell
