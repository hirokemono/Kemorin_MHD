!
!      module t_control_data_4_refine
!
!      Written by Kemorin on Oct., 2007
!
!!      subroutine read_control_data_4_refiner(refine_ctl)
!!      subroutine read_ctl_data_4_refine_mesh(refine_ctl)
!!      subroutine dealloc_control_data_4_refiner(refine_ctl)
!
      module t_control_data_4_refine
!
      use m_precision
      use m_constants
!
      use t_ctl_data_4_platforms
      use t_read_control_elements
      use t_control_array_character
      use t_control_array_charaint
      use t_control_array_character2
      use skip_comment_f
!
      implicit    none
!
      integer (kind = kint), parameter :: control_file_code = 13
      character (len = kchara), parameter                               &
     &         :: control_file_name = 'ctl_refine'
!
!
      type control_data_4_refine
        type(platform_data_control) :: source_plt
        type(platform_data_control) :: refined_plt
!
        type(read_character_item) :: coarse_2_fine_head_ctl
        type(read_character_item) :: fine_2_course_head_ctl
        type(read_character_item) :: refine_info_head_ctl
        type(read_character_item) :: old_refine_info_head_ctl
!
        type(read_character_item) :: interpolate_type_ctl
!
        type(ctl_array_c2) :: refined_ele_grp_ctl
        type(ctl_array_ci) :: refine_i_ele_grp_ctl
!
        integer (kind=kint) :: i_refine_ctl = 0
        integer (kind=kint) :: i_single_refine_files =  0
        integer (kind=kint) :: i_refine_param = 0
      end type control_data_4_refine
!
!
!   Top level
!
      character(len=kchara), parameter :: hd_refine_ctl                 &
     &                      = 'refine_control'
!
!   2nd level for partitioner_control
!
      character(len=kchara), parameter :: hd_single_refine_files        &
     &                      = 'single_refined_table_ctl'
      character(len=kchara), parameter :: hd_refine_param               &
     &                      = 'refine_parameter_ctl'
      character(len=kchara), parameter                                  &
     &                    :: hd_platform = 'data_files_def'
      character(len=kchara), parameter                                  &
     &                    :: hd_new_data = 'new_data_files_def'
!
!   3rd level for partitioner_control
!
      character(len=kchara), parameter :: hd_course_to_fine_ctl         &
     &                      = 'cource_to_fine_table_ctl'
      character(len=kchara), parameter :: hd_fine_to_course_ctl         &
     &                      = 'fine_to_cource_table_ctl'
      character(len=kchara), parameter :: hd_refine_info_ctl            &
     &                      = 'refine_info_head_ctl'
      character(len=kchara), parameter :: hd_old_refine_info_ctl        &
     &                      = 'old_refine_info_head_ctl'
!
!   3rd level for refine_parameter_ctl
!
      character(len=kchara), parameter :: hd_itp_type                   &
     &                      = 'interpolate_type_ctl'
      character(len=kchara), parameter :: hd_num_ref_type               &
     &                      = 'refine_data_ctl'
      character(len=kchara), parameter :: hd_num_ref_code               &
     &                      = 'refine_code_ctl'
!
!
      private :: control_file_name
      private :: hd_refine_ctl, hd_single_refine_files
      private :: hd_refine_param, hd_platform, hd_new_data
      private :: hd_course_to_fine_ctl, hd_fine_to_course_ctl
      private :: hd_refine_info_ctl, hd_old_refine_info_ctl
!
      private :: read_refine_control_data
      private :: read_ctl_data_4_refine_type
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_control_data_4_refiner(refine_ctl)
!
      type(control_data_4_refine), intent(inout) :: refine_ctl
!
      type(buffer_for_control) :: c_buf1
!
!
      call init_buffer_for_control(control_file_code,                   &
     &                             control_file_name, izero, c_buf1)
      open (c_buf1%id_file, file = c_buf1%file_name)
!
      do
        call load_one_line_from_control(c_buf1%id_file,                 &
     &                                  hd_refine_ctl, c_buf1)
        if(c_buf1%iend .gt. 0) exit
!
        call read_refine_control_data                                   &
     &     (c_buf1%id_file, hd_refine_ctl, refine_ctl, c_buf1)
        if(refine_ctl%i_refine_ctl .gt. 0) exit
      end do
      close(c_buf1%id_file)
!
      if(c_buf1%iend .gt. 0) stop 'control file is broken.'
!
      end subroutine read_control_data_4_refiner
!
! -----------------------------------------------------------------------
!
      subroutine dealloc_control_data_4_refiner(refine_ctl)
!
      type(control_data_4_refine), intent(inout) :: refine_ctl
!
!
      call dealloc_control_array_c2(refine_ctl%refined_ele_grp_ctl)
      call dealloc_control_array_c_i(refine_ctl%refine_i_ele_grp_ctl)
!
      refine_ctl%coarse_2_fine_head_ctl%iflag =   0
      refine_ctl%fine_2_course_head_ctl%iflag =   0
      refine_ctl%refine_info_head_ctl%iflag =     0
      refine_ctl%old_refine_info_head_ctl%iflag = 0
!
      refine_ctl%interpolate_type_ctl%iflag = 0
!
      end subroutine dealloc_control_data_4_refiner
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine read_refine_control_data                               &
     &         (id_control, hd_block, refine_ctl, c_buf)
!
      use ctl_data_platforms_IO
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(control_data_4_refine), intent(inout) :: refine_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(refine_ctl%i_refine_ctl .gt. 0) return
      call init_platforms_labels(hd_platform, refine_ctl%source_plt)
      call init_platforms_labels(hd_new_data, refine_ctl%refined_plt)
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(id_control, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_platforms                                     &
     &     (id_control, hd_platform, refine_ctl%source_plt, c_buf)
        call read_control_platforms                                     &
     &     (id_control, hd_new_data, refine_ctl%refined_plt, c_buf)
        call read_ctl_data_4_refine_mesh                                &
     &     (id_control, hd_single_refine_files, refine_ctl, c_buf)
        call read_ctl_data_4_refine_type                                &
     &     (id_control, hd_refine_param, refine_ctl, c_buf)
      end do
      refine_ctl%i_refine_ctl = 1
!
      end subroutine read_refine_control_data
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine read_ctl_data_4_refine_mesh                            &
     &         (id_control, hd_block, refine_ctl, c_buf)
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(control_data_4_refine), intent(inout) :: refine_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(refine_ctl%i_single_refine_files .gt. 0) return
      do
        call load_one_line_from_control(id_control, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_chara_ctl_type(c_buf, hd_course_to_fine_ctl,          &
     &      refine_ctl%coarse_2_fine_head_ctl)
        call read_chara_ctl_type(c_buf, hd_fine_to_course_ctl,          &
     &      refine_ctl%fine_2_course_head_ctl)
!
        call read_chara_ctl_type(c_buf, hd_refine_info_ctl,             &
     &      refine_ctl%refine_info_head_ctl)
        call read_chara_ctl_type(c_buf, hd_old_refine_info_ctl,         &
     &      refine_ctl%old_refine_info_head_ctl)
      end do
      refine_ctl%i_single_refine_files = 1
!
      end subroutine read_ctl_data_4_refine_mesh
!
! -----------------------------------------------------------------------
!
      subroutine read_ctl_data_4_refine_type                            &
     &         (id_control, hd_block, refine_ctl, c_buf)
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(control_data_4_refine), intent(inout) :: refine_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(refine_ctl%i_refine_param .gt. 0) return
      do
        call load_one_line_from_control(id_control, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_array_c2(id_control,                          &
     &      hd_num_ref_type, refine_ctl%refined_ele_grp_ctl, c_buf)
!
        call read_control_array_c_i(id_control,                         &
     &      hd_num_ref_code, refine_ctl%refine_i_ele_grp_ctl, c_buf)
!
        call read_chara_ctl_type                                        &
     &     (c_buf, hd_itp_type, refine_ctl%interpolate_type_ctl)
      end do
      refine_ctl%i_refine_param = 1
!
      end subroutine read_ctl_data_4_refine_type
!
! -----------------------------------------------------------------------!
      end module t_control_data_4_refine
