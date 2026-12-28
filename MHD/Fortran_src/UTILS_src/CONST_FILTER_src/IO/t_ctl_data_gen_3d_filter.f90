!>@file   t_ctl_data_gen_3d_filter.f90
!!@brief  module t_ctl_data_gen_3d_filter
!!
!!@author  H. Matsui
!!@date Programmed in May. 2006
!
!>@brief control data for 3D filter functions
!!
!!@verbatim
!!      subroutine read_control_4_gen_filter(filter3d_ctl)
!!      subroutine read_control_4_sort_filter(filter3d_ctl)
!!      subroutine dealloc_const_filter_ctl_data(fil_area_c)
!!        type(ctl_data_gen_3d_filter), intent(inout) :: filter3d_ctl
!!        type(ctl_data_gen_3d_filter), intent(inout) :: fil_area_c
!!      subroutine write_const_filter_ctl_data(filter3d_ctl, c_buf)
!!        type(ctl_data_gen_3d_filter), intent(in) :: filter3d_ctl
!!        integer(kind = kint), intent(inout) :: level
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!@endverbatim
!
      module t_ctl_data_gen_3d_filter
!
      use m_precision
      use t_read_control_elements
      use t_ctl_data_3d_filter
      use t_ctl_data_gen_filter
      use t_ctl_data_4_platforms
      use t_ctl_data_filter_files
      use t_ctl_data_org_filter_fname
      use t_ctl_data_filter_esize
      use skip_comment_f
!
      implicit  none
!
!
      integer(kind = kint), parameter, private                          &
     &                     :: id_filter_ctl_file = 11
!
!
      type ctl_data_gen_3d_filter
!>        Block name
        character(len=kchara) :: block_name = 'LIC_ctl'
!
!>        Structure for file settings
        type(platform_data_control) :: gen_filter_plt
!
        type(ctl_data_gen_filter) :: gen_f_ctl
!>        Structure for filtering files
        type(filter_file_control) :: ffile_3d_ctl
!>        Structure for element size evaluation
        type(ctl_data_filter_esize) :: esize_ctl
!>        Structure for filtering area
        type(filter_3d_area_ctl) :: fil_area_c
!>        Structure for filtering files
        type(org_filter_prefix_ctls) :: org_fil_files_ctl
!
        logical :: flag_filter_control = .FALSE.
      end type ctl_data_gen_3d_filter
!
!     Top level
!
      character(len=kchara), parameter                                  &
     &         :: hd_filter_control = 'const_filter'
!
!     2nd level for const_filter
!
      character(len=kchara), parameter                                  &
     &                    :: hd_platform = 'data_files_def'
      character(len=kchara), parameter                                  &
     &                    :: hd_filter_fnames = 'filter_files_def'
      character(len=kchara), parameter                                  &
     &         :: hd_filter_param_ctl = 'filter_control'
      character(len=kchara), parameter                                  &
     &         :: hd_filter_area_ctl =  'filter_area_ctl'
      character(len=kchara), parameter                                  &
     &         :: hd_deltax_ctl =       'element_size_ctl'
      character(len=kchara), parameter                                  &
     &         :: hd_org_filter_fnames =  'orginal_filter_files_ctl'
!
      private :: hd_filter_control, hd_platform
      private :: hd_filter_fnames, hd_org_filter_fnames, hd_deltax_ctl
      private :: hd_filter_area_ctl, hd_filter_param_ctl
      private :: init_const_filter_ctl_data
      private :: read_const_filter_ctl_data
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine read_control_4_gen_filter(file_name, filter3d_ctl)
!
      character(len=kchara), intent(in) :: file_name
      type(ctl_data_gen_3d_filter), intent(inout) :: filter3d_ctl
!
      type(buffer_for_control) :: c_buf1
!
!
      call init_const_filter_ctl_data(hd_filter_control,                &
     &                                filter3d_ctl)
      call init_buffer_for_control(id_filter_ctl_file, file_name,       &
     &                             izero, c_buf1)
      open(c_buf1%id_file, file=c_buf1%file_name, status='old')
!
      do
        call load_one_line_from_control(c_buf1%id_file,                 &
     &                                  hd_filter_control, c_buf1)
        if(c_buf1%iend .gt. 0) exit
!
        call read_const_filter_ctl_data(hd_filter_control,              &
     &                                  filter3d_ctl, c_buf1)
        if(filter3d_ctl%flag_filter_control) exit
      end do
      close(c_buf1%id_file)
      if(c_buf1%iend .gt. 0)                                            &
     &     filter3d_ctl%flag_filter_control = .TRUE.
!
      end subroutine read_control_4_gen_filter
!
!  ---------------------------------------------------------------------
!
      subroutine read_control_4_sort_filter(file_name, filter3d_ctl)
!
      character(len=kchara), intent(in) :: file_name
      type(ctl_data_gen_3d_filter), intent(inout) :: filter3d_ctl
!
      type(buffer_for_control) :: c_buf1
!
!
      call init_const_filter_ctl_data(hd_filter_control,                &
     &                                filter3d_ctl)
      call init_buffer_for_control(id_filter_ctl_file, file_name,       &
     &                             izero, c_buf1)
      open(c_buf1%id_file, file=c_buf1%file_name, status='old')
!
      do
        call load_one_line_from_control(c_buf1%id_file,                 &
     &                                  hd_filter_control, c_buf1)
        if(c_buf1%iend .gt. 0) exit
!
        call read_const_filter_ctl_data(hd_filter_control,              &
     &                                  filter3d_ctl, c_buf1)
        if(filter3d_ctl%flag_filter_control) exit
      end do
      close(c_buf1%id_file)
      if(c_buf1%iend .gt. 0)                                            &
     &     filter3d_ctl%flag_filter_control = .TRUE.
!
      end subroutine read_control_4_sort_filter
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine init_const_filter_ctl_data(hd_block, filter3d_ctl)
!
      use ctl_data_platforms_IO
      use ctl_block_platforms_IO
      use ctl_data_gen_filter_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      type(ctl_data_gen_3d_filter), intent(inout) :: filter3d_ctl
!
!
      filter3d_ctl%block_name = hd_block
      call init_filter_param_ctl(hd_block, filter3d_ctl%gen_f_ctl)
      call init_element_size_ctl(hd_deltax_ctl, filter3d_ctl%esize_ctl)
      call init_filter_area_ctl(hd_filter_area_ctl,                     &
     &                          filter3d_ctl%fil_area_c)
      call init_org_filter_fnames_ctl(hd_org_filter_fnames,             &
     &                                filter3d_ctl%org_fil_files_ctl)
      call init_platforms_labels(hd_platform,                           &
     &                           filter3d_ctl%gen_filter_plt)
      call init_filter_fnames_ctl_label(hd_filter_fnames,               &
     &                                  filter3d_ctl%ffile_3d_ctl)
!
      end subroutine init_const_filter_ctl_data
!
!  ---------------------------------------------------------------------
!
      subroutine read_const_filter_ctl_data(hd_block,                   &
     &                                      filter3d_ctl, c_buf)
!
      use ctl_data_platforms_IO
      use ctl_block_platforms_IO
      use ctl_data_gen_filter_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      type(ctl_data_gen_3d_filter), intent(inout) :: filter3d_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(filter3d_ctl%flag_filter_control) return
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
!
        call read_control_platforms(hd_platform,                        &
     &                              filter3d_ctl%gen_filter_plt, c_buf)
!
        call read_filter_param_ctl(hd_filter_param_ctl,                 &
     &                             filter3d_ctl%gen_f_ctl, c_buf)
        call read_filter_fnames_control(hd_filter_fnames,               &
     &                                filter3d_ctl%ffile_3d_ctl, c_buf)
!
        call read_filter_area_ctl(hd_filter_area_ctl,                   &
     &                            filter3d_ctl%fil_area_c, c_buf)
        call read_element_size_ctl(hd_deltax_ctl,                       &
     &                             filter3d_ctl%esize_ctl, c_buf)
        call read_org_filter_fnames_ctl(hd_org_filter_fnames,           &
     &                           filter3d_ctl%org_fil_files_ctl, c_buf)
      end do
      filter3d_ctl%flag_filter_control = .TRUE.
!
      end subroutine read_const_filter_ctl_data
!
!   --------------------------------------------------------------------
!
      subroutine write_const_filter_ctl_data(filter3d_ctl, c_buf)
!
      use ctl_block_platforms_IO
      use ctl_data_gen_filter_IO
      use write_control_elements
!
      type(ctl_data_gen_3d_filter), intent(in) :: filter3d_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(filter3d_ctl%flag_filter_control .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       filter3d_ctl%block_name)
      call write_control_platforms(filter3d_ctl%gen_filter_plt, c_buf)
!
      call write_filter_param_ctl(filter3d_ctl%gen_f_ctl, c_buf)
      call write_filter_fnames_control(filter3d_ctl%ffile_3d_ctl,       &
     &                                 c_buf)
!
      call write_filter_area_ctl(filter3d_ctl%fil_area_c, c_buf)
      call write_element_size_ctl(filter3d_ctl%esize_ctl, c_buf)
      call write_org_filter_fnames_ctl                                  &
     &   (filter3d_ctl%org_fil_files_ctl, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
&                                           filter3d_ctl%block_name)
!
      end subroutine write_const_filter_ctl_data
!
!   --------------------------------------------------------------------
!
      subroutine dealloc_const_filter_ctl_data(filter3d_ctl)
!
      type(ctl_data_gen_3d_filter), intent(inout) :: filter3d_ctl
!
!
      call reset_control_platforms(filter3d_ctl%gen_filter_plt)
      call dealloc_filter_param_ctl(filter3d_ctl%gen_f_ctl)
!
      call reset_filter_fnames_control(filter3d_ctl%ffile_3d_ctl)
      call dealloc_filter_area_ctl(filter3d_ctl%fil_area_c)
      call reset_element_size_ctl(filter3d_ctl%esize_ctl)
      call reset_org_filter_fnames_ctl(filter3d_ctl%org_fil_files_ctl)
!
      filter3d_ctl%flag_filter_control = .FALSE.
!
      end subroutine dealloc_const_filter_ctl_data
!
!  ---------------------------------------------------------------------
!
      end module t_ctl_data_gen_3d_filter
