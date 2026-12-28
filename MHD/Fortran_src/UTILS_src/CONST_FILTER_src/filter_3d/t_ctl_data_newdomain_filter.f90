!>@file   t_ctl_data_newdomain_filter.f90
!!@brief  module t_ctl_data_newdomain_filter
!!
!!@author  H. Matsui
!!@date Programmed in May. 2006
!
!>@brief Control inputs for PVR projection and streo parameter
!!
!!@verbatim
!!      subroutine read_control_filter_newdomain(newd_fil_ctl, c_buf)
!!      subroutine write_control_filter_newdomain(newd_fil_ctl, c_buf)
!!        type(ctl_data_newdomain_filter), intent(inout) :: newd_fil_ctl
!!        type(buffer_for_control), intent(inout) :: c_buf
!!@endverbatim
!
      module t_ctl_data_newdomain_filter
!
      use m_precision
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_4_platforms
      use t_ctl_data_filter_files
      use t_ctl_data_3d_filter
      use t_ctl_data_org_filter_fname
!
      implicit  none
!
      type ctl_data_newdomain_filter
        type(platform_data_control) :: org_filter_plt
        type(platform_data_control) :: new_filter_plt
        type(org_filter_prefix_ctls) :: org_filter_file_ctls
!
!>        Structure for filtering files
        type(filter_file_control) :: ffile_ndom_ctl
!
        logical :: flag_filter_newdomain_ctl = .FALSE.
      end type ctl_data_newdomain_filter
!
!     Top level
!
      character(len=kchara), parameter , private                        &
     &         :: hd_filter_newdomain_ctl = 'change_filter_domain_ctl'
!
!
      character(len=kchara), parameter , private                        &
     &                    :: hd_platform = 'data_files_def'
!
      character(len=kchara), parameter , private                        &
     &                    :: hd_new_data = 'new_data_files_def'
      character(len=kchara), parameter , private                        &
     &                    :: hd_filter_fnames = 'filter_files_def'
      character(len=kchara), parameter , private                        &
     &         :: hd_org_filter_fnames =  'orginal_filter_files_ctl'
!
      private :: read_ctl_filter_newdomain_data
      private :: write_ctl_filter_newdomain_data
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine read_control_filter_newdomain(newd_fil_ctl, c_buf)
!
      use skip_comment_f
!
      type(ctl_data_newdomain_filter), intent(inout) :: newd_fil_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      c_buf%level = c_buf%level + 1
      open(c_buf%id_file, file=c_buf%file_name, status='old')
!
      do
        call load_one_line_from_control                                 &
     &     (c_buf%id_file, hd_filter_newdomain_ctl, c_buf)
        if(c_buf%iend .gt. 0) exit
!
        call read_ctl_filter_newdomain_data(hd_filter_newdomain_ctl,    &
     &                                      newd_fil_ctl, c_buf)
        if(newd_fil_ctl%flag_filter_newdomain_ctl) exit
      end do
      close(c_buf%id_file)
!
      c_buf%level = c_buf%level - 1
!
      end subroutine read_control_filter_newdomain
!
!   --------------------------------------------------------------------
!
      subroutine write_control_filter_newdomain(newd_fil_ctl, c_buf)
!
      use delete_data_files
!
      type(ctl_data_newdomain_filter), intent(in) :: newd_fil_ctl
!
      type(buffer_for_control), intent(inout) :: c_buf
!
      if(check_file_exist(c_buf%file_name)) then
        write(*,*) 'File ', trim(c_buf%file_name), ' exist. Continue?'
        read(*,*)
      end if
!
      c_buf%level = c_buf%level + 1
      open(c_buf%id_file, file=c_buf%file_name)
      call write_ctl_filter_newdomain_data(hd_filter_newdomain_ctl,     &
     &                                     newd_fil_ctl, c_buf)
      close(c_buf%id_file)
      c_buf%level = c_buf%level - 1
!
      end subroutine write_control_filter_newdomain
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine read_ctl_filter_newdomain_data(hd_block,               &
     &                                          newd_fil_ctl, c_buf)
!
      use ctl_data_platforms_IO
      use ctl_block_platforms_IO
      use skip_comment_f
!
      character(len=kchara), intent(in) :: hd_block
!
      type(ctl_data_newdomain_filter), intent(inout) :: newd_fil_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      if(newd_fil_ctl%flag_filter_newdomain_ctl) return
      call init_platforms_labels(hd_platform,                           &
     &                           newd_fil_ctl%org_filter_plt)
      call init_platforms_labels(hd_new_data,                           &
     &                           newd_fil_ctl%new_filter_plt)
      call init_filter_fnames_ctl_label(hd_filter_fnames,               &
     &                                  newd_fil_ctl%ffile_ndom_ctl)
      call init_org_filter_fnames_ctl(hd_org_filter_fnames,             &
     &                               newd_fil_ctl%org_filter_file_ctls)
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
!
        call read_control_platforms(hd_platform,                        &
     &                              newd_fil_ctl%org_filter_plt, c_buf)
        call read_control_platforms(hd_new_data,                        &
     &                              newd_fil_ctl%new_filter_plt, c_buf)
        call read_filter_fnames_control(hd_filter_fnames,               &
     &                              newd_fil_ctl%ffile_ndom_ctl, c_buf)
        call read_org_filter_fnames_ctl(hd_org_filter_fnames,           &
     &                        newd_fil_ctl%org_filter_file_ctls, c_buf)
      end do
      newd_fil_ctl%flag_filter_newdomain_ctl = .TRUE.
!
      end subroutine read_ctl_filter_newdomain_data
!
!   --------------------------------------------------------------------
!
      subroutine write_ctl_filter_newdomain_data(hd_block,              &
     &                                           newd_fil_ctl, c_buf)
!
      use ctl_block_platforms_IO
      use write_control_elements
      use skip_comment_f
!
      character(len=kchara), intent(in) :: hd_block
      type(ctl_data_newdomain_filter), intent(in) :: newd_fil_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      if(newd_fil_ctl%flag_filter_newdomain_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       hd_block)
      call write_control_platforms(newd_fil_ctl%org_filter_plt, c_buf)
      call write_control_platforms(newd_fil_ctl%new_filter_plt, c_buf)
      call write_filter_fnames_control(newd_fil_ctl%ffile_ndom_ctl,     &
     &                                 c_buf)
      call write_org_filter_fnames_ctl                                  &
     &   (newd_fil_ctl%org_filter_file_ctls, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      hd_block)
!
      end subroutine write_ctl_filter_newdomain_data
!
!   --------------------------------------------------------------------
!
      subroutine reset_ctl_filter_newdomain_data(newd_fil_ctl)
!
      type(ctl_data_newdomain_filter), intent(inout) :: newd_fil_ctl
!
!
      call reset_control_platforms(newd_fil_ctl%org_filter_plt)
      call reset_control_platforms(newd_fil_ctl%new_filter_plt)
      call reset_filter_fnames_control(newd_fil_ctl%ffile_ndom_ctl)
      call reset_org_filter_fnames_ctl                                  &
     &   (newd_fil_ctl%org_filter_file_ctls)
!
      newd_fil_ctl%flag_filter_newdomain_ctl = .FALSE.
!
      end subroutine reset_ctl_filter_newdomain_data
!
!  ---------------------------------------------------------------------
!
      end module t_ctl_data_newdomain_filter
