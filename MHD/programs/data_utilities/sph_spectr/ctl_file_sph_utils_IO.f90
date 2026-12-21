!
!      module ctl_file_sph_utils_IO
!
!        programmed by H.Matsui on Oct., 2007
!
!!      subroutine read_control_data_sph_utils(file_name, spu_ctl)
!!        character(len=kchara), intent(in) :: file_name
!!        type(spherical_spectr_data_util_ctl), intent(inout) :: spu_ctl
!!      subroutine write_control_data_sph_utils(file_name, spu_ctl)
!!        character(len=kchara), intent(in) :: file_name
!!        type(spherical_spectr_data_util_ctl), intent(in) :: spu_ctl
!
      module ctl_file_sph_utils_IO
!
      use m_precision
      use m_constants
      use m_machine_parameter
      use t_ctl_data_4_sph_utils
      use t_read_control_elements
      use t_ctl_data_4_platforms
      use t_ctl_data_4_FEM_mesh
      use t_ctl_data_4_fields
      use t_ctl_data_4_time_steps
      use t_ctl_data_4_sph_monitor
      use t_control_array_character
      use t_control_array_real
      use skip_comment_f
!
      implicit  none
!
      integer (kind = kint) :: control_file_code = 13
!
!   Top level
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_sph_trans_ctl = 'spherical_transform'
!
!   1st level
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_sph_trans_model =  'model'
      character(len=kchara), parameter, private                         &
     &                    :: hd_sph_trans_params = 'sph_transform_ctl'
!
!   2nd level
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_platform = 'data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_org_data = 'org_data_files_def'
      character(len=kchara), parameter, private                         &
     &                    :: hd_FEM_mesh = 'FEM_mesh_ctl'
      character(len=kchara), parameter, private                         &
     &                    :: hd_pick_sph = 'sph_monitor_ctl'
!
      private :: control_file_code
      private :: read_sph_utils_control_data
      private :: read_sph_utils_ctl_items
      private :: write_sph_utils_control_data
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_control_data_sph_utils(file_name, spu_ctl)
!
      character(len=kchara), intent(in) :: file_name
      type(spherical_spectr_data_util_ctl), intent(inout) :: spu_ctl
!
      type(buffer_for_control) :: c_buf1
!
!
      call init_buffer_for_control(control_file_code,                   &
     &                             file_name, izero, c_buf1)
      open(c_buf1%id_file, file=c_buf1%file_name)
!
      do
        call load_one_line_from_control(c_buf1%id_file,                 &
     &                                  hd_sph_trans_ctl, c_buf1)
        if(c_buf1%iend .gt. 0) exit
!
        call read_sph_utils_control_data(hd_sph_trans_ctl,              &
     &                                   spu_ctl, c_buf1)
        if(spu_ctl%i_sph_trans_ctl .gt. 0) exit
      end do
      close(c_buf1%id_file)
!
      if(c_buf1%iend .gt. 0)                                            &
     &              spu_ctl%i_sph_trans_ctl = c_buf1%iend
!
      end subroutine read_control_data_sph_utils
!
! -----------------------------------------------------------------------
!
      subroutine write_control_data_sph_utils(file_name, spu_ctl)
!
      use delete_data_files
!
      character(len=kchara), intent(in) :: file_name
      type(spherical_spectr_data_util_ctl), intent(in) :: spu_ctl
!
      type(buffer_for_control) :: c_buf1
!
!
      call init_buffer_for_control(control_file_code,                   &
     &                             file_name, izero, c_buf1)
      if(check_file_exist(c_buf1%file_name)) then
        write(*,*) 'File ', trim(c_buf1%file_name), ' exist. Continue?'
        read(*,*)
      end if
!
      write(*,*) 'Write control file: ', trim(c_buf1%file_name)
      open (c_buf1%id_file, file = c_buf1%file_name)
      call write_sph_utils_control_data(hd_sph_trans_ctl,               &
     &                                  spu_ctl, c_buf1)
      close(c_buf1%id_file)
!
      end subroutine write_control_data_sph_utils
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine read_sph_utils_control_data(hd_block, spu_ctl, c_buf)
!
      use ctl_data_platforms_IO
      use ctl_data_sph_monitor_IO
!
      character(len=kchara), intent(in) :: hd_block
!
      type(spherical_spectr_data_util_ctl), intent(inout) :: spu_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(spu_ctl%i_sph_trans_ctl .gt. 0) return
      call init_platforms_labels(hd_platform, spu_ctl%plt)
      call init_platforms_labels(hd_org_data, spu_ctl%org_plt)
      call init_FEM_mesh_ctl_label(hd_FEM_mesh, spu_ctl%Fmesh_ctl)
      call init_sph_monitoring_labels(hd_pick_sph,                      &
     &                                spu_ctl%smonitor_ctl)
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_sph_utils_ctl_items(spu_ctl, c_buf)
      end do
      spu_ctl%i_sph_trans_ctl = 1
!
      end subroutine read_sph_utils_control_data
!
! -----------------------------------------------------------------------
!
      subroutine read_sph_utils_ctl_items(spu_ctl, c_buf)
!
      use ctl_data_platforms_IO
      use ctl_block_sph_mntr_IO_wrap
!
      type(spherical_spectr_data_util_ctl), intent(inout) :: spu_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_control_platforms(c_buf%id_file, hd_platform,           &
     &                            spu_ctl%plt, c_buf)
      call read_control_platforms(c_buf%id_file, hd_org_data,           &
     &                            spu_ctl%org_plt, c_buf)
      call read_FEM_mesh_control(c_buf%id_file, hd_FEM_mesh,            &
     &                           spu_ctl%Fmesh_ctl, c_buf)
!
      call read_sph_trans_model_ctl(hd_sph_trans_model, spu_ctl, c_buf)
      call read_sph_trans_params_ctl                                    &
     &   (c_buf%id_file, hd_sph_trans_params, spu_ctl, c_buf)
!
      call sel_read_ctl_block_sph_monitor(hd_pick_sph,                  &
     &                                    spu_ctl%fname_sph_monitor,    &
     &                                    spu_ctl%smonitor_ctl, c_buf)
!
      end subroutine read_sph_utils_ctl_items
!
! -----------------------------------------------------------------------
!
      subroutine write_sph_utils_control_data(hd_block, spu_ctl, c_buf)
!
      use ctl_data_platforms_IO
      use ctl_block_sph_mntr_IO_wrap
      use write_control_elements
!
      character(len=kchara), intent(in) :: hd_block
      type(spherical_spectr_data_util_ctl), intent(in) :: spu_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      if(spu_ctl%i_sph_trans_ctl .le. 0) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,             &
     &                                       c_buf%level, hd_block)
      call write_control_platforms(c_buf%id_file, hd_platform,          &
     &                             spu_ctl%plt, c_buf%level)
      call write_control_platforms(c_buf%id_file, hd_org_data,          &
     &                             spu_ctl%org_plt, c_buf%level)
      call write_FEM_mesh_control(c_buf%id_file,                        &
     &                            spu_ctl%Fmesh_ctl, c_buf%level)
!
      call write_sph_trans_model_ctl(hd_sph_trans_model,                &
     &                               spu_ctl, c_buf)
      call write_sph_trans_params_ctl(c_buf%id_file,                    &
     &    hd_sph_trans_params, spu_ctl, c_buf%level)
!
      call sel_write_ctl_block_sph_monitor(hd_pick_sph,                 &
     &                                     spu_ctl%fname_sph_monitor,   &
     &                                     spu_ctl%smonitor_ctl, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file,              &
     &                                      c_buf%level, hd_block)
!
      end subroutine write_sph_utils_control_data
!
! -----------------------------------------------------------------------
!
      end module ctl_file_sph_utils_IO
