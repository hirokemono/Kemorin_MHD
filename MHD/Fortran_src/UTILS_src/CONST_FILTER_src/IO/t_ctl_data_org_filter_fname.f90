!>@file   t_ctl_data_org_filter_fname.f90
!!@brief  module t_ctl_data_org_filter_fname
!!
!!@author  H. Matsui
!!@date Programmed in May. 2006
!
!>@brief control data for 3D filter functions
!!
!!@verbatim
!!      subroutine init_org_filter_fnames_ctl(hd_block,                 &
!!     &                                      org_fil_files_ctl)
!!      subroutine bcast_org_filter_fnames_ctl(org_fil_files_ctl)
!!      subroutine read_org_filter_fnames_ctl(hd_block,                 &
!!     &                                      org_fil_files_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(org_filter_prefix_ctls), intent(inout):: org_fil_files_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_org_filter_fnames_ctl(org_fil_files_ctl, c_buf)
!!      subroutine reset_org_filter_fnames_ctl(org_fil_files_ctl)
!!        type(org_filter_prefix_ctls), intent(inout)                   &
!!       &                             :: org_fil_files_ctl
!!
!!
!!      begin org_filter_filtes_ctl
!!        org_filter_file_header       'org/filter_node'
!!        org_filter_elength_header    'org/filter_elength'
!!        org_filter_moment_header     'org/filter_moms'
!!        org_filter_coefs_header      'org/filter_coef'
!!      end org_filter_filtes_ctl
!!@endverbatim
      module t_ctl_data_org_filter_fname
!
      use m_precision
!
      use m_machine_parameter
      use t_read_control_elements
      use t_control_array_character
      use skip_comment_f
!
      implicit  none
!
!
      type org_filter_prefix_ctls
        character(len = kchara) :: block_name
        type(read_character_item) :: org_filter_head_ctl
        type(read_character_item) :: org_filter_coef_head_ctl
        type(read_character_item) :: org_filter_elen_head_ctl
        type(read_character_item) :: org_filter_moms_head_ctl
!
        logical :: flag_org_fil_fnames = .FALSE.
      end type org_filter_prefix_ctls
!
!     flags for filter file headers
!
      character(len=kchara), parameter, private                         &
     &         :: hd_org_filter_head =      'org_filter_file_header'
      character(len=kchara), parameter, private                         &
     &         :: hd_org_filter_elen_head = 'org_filter_elength_header'
      character(len=kchara), parameter, private                         &
     &         :: hd_org_filter_moms_head = 'org_filter_moment_header'
      character(len=kchara), parameter, private                         &
     &         :: hd_org_filter_coef_head = 'org_filter_coefs_header'
!
      integer(kind = kint), parameter, private                          &
     &         :: maxlen = max(len_trim(hd_org_filter_head),            &
     &                         len_trim(hd_org_filter_coef_head),       &
     &                         len_trim(hd_org_filter_elen_head),       &
     &                         len_trim(hd_org_filter_moms_head))
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine reset_org_filter_fnames_ctl(org_fil_files_ctl)
!
      type(org_filter_prefix_ctls), intent(inout) :: org_fil_files_ctl
!
!
      org_fil_files_ctl%org_filter_head_ctl%iflag =      0
      org_fil_files_ctl%org_filter_coef_head_ctl%iflag = 0
      org_fil_files_ctl%org_filter_elen_head_ctl%iflag = 0
      org_fil_files_ctl%org_filter_moms_head_ctl%iflag = 0
      org_fil_files_ctl%flag_org_fil_fnames = .FALSE.
!
      end subroutine reset_org_filter_fnames_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine bcast_org_filter_fnames_ctl(org_fil_files_ctl)
!
      use calypso_mpi
      use calypso_mpi_char
      use calypso_mpi_logical
      use bcast_control_arrays
      use transfer_to_long_integers
!
      type(org_filter_prefix_ctls), intent(inout) :: org_fil_files_ctl
!
!
      call bcast_ctl_type_c1(org_fil_files_ctl%org_filter_head_ctl)
      call bcast_ctl_type_c1                                            &
     &   (org_fil_files_ctl%org_filter_coef_head_ctl)
      call bcast_ctl_type_c1                                            &
     &   (org_fil_files_ctl%org_filter_elen_head_ctl)
      call bcast_ctl_type_c1                                            &
     &   (org_fil_files_ctl%org_filter_moms_head_ctl)
!
      call calypso_mpi_bcast_one_logical                                &
     &   (org_fil_files_ctl%flag_org_fil_fnames, 0)
      call calypso_mpi_bcast_character(org_fil_files_ctl%block_name,    &
     &                                 cast_long(kchara), 0)
!
!
      end subroutine bcast_org_filter_fnames_ctl
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine init_org_filter_fnames_ctl(hd_block,                   &
     &                                      org_fil_files_ctl)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(org_filter_prefix_ctls), intent(inout) :: org_fil_files_ctl
!
!
      org_fil_files_ctl%block_name = hd_block
      call init_chara_ctl_item_label(hd_org_filter_head,                &
     &    org_fil_files_ctl%org_filter_head_ctl)
      call init_chara_ctl_item_label(hd_org_filter_coef_head,           &
     &    org_fil_files_ctl%org_filter_coef_head_ctl)
      call init_chara_ctl_item_label(hd_org_filter_elen_head,           &
     &    org_fil_files_ctl%org_filter_elen_head_ctl)
      call init_chara_ctl_item_label(hd_org_filter_moms_head,           &
     &    org_fil_files_ctl%org_filter_moms_head_ctl)
!
      end subroutine init_org_filter_fnames_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine read_org_filter_fnames_ctl(hd_block,                   &
     &                                      org_fil_files_ctl, c_buf)
!
      character(len=kchara), intent(in) :: hd_block
!
      type(org_filter_prefix_ctls), intent(inout) :: org_fil_files_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(org_fil_files_ctl%flag_org_fil_fnames) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
!
        call read_chara_ctl_type(c_buf, hd_org_filter_head,             &
     &      org_fil_files_ctl%org_filter_head_ctl)
        call read_chara_ctl_type(c_buf, hd_org_filter_coef_head,        &
     &      org_fil_files_ctl%org_filter_coef_head_ctl)
        call read_chara_ctl_type(c_buf, hd_org_filter_elen_head,        &
     &      org_fil_files_ctl%org_filter_elen_head_ctl)
        call read_chara_ctl_type(c_buf, hd_org_filter_moms_head,        &
     &      org_fil_files_ctl%org_filter_moms_head_ctl)
      end do
      org_fil_files_ctl%flag_org_fil_fnames = .TRUE.
!
      end subroutine read_org_filter_fnames_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine write_org_filter_fnames_ctl(org_fil_files_ctl, c_buf)
!
      use write_control_elements
!
      type(org_filter_prefix_ctls), intent(in) :: org_fil_files_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(org_fil_files_ctl%flag_org_fil_fnames .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                    org_fil_files_ctl%block_name)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    org_fil_files_ctl%org_filter_head_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    org_fil_files_ctl%org_filter_coef_head_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    org_fil_files_ctl%org_filter_elen_head_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    org_fil_files_ctl%org_filter_moms_head_ctl)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                    org_fil_files_ctl%block_name)
!
      end subroutine write_org_filter_fnames_ctl
!
!  ---------------------------------------------------------------------
!
      end module t_ctl_data_org_filter_fname
