!>@file   t_ctl_data_FEM_sleeve_size.f90
!!        module t_ctl_data_FEM_sleeve_size
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!> @brief Control input routine for data file headers
!!
!!@verbatim
!!      subroutine init_FEM_sleeve_ctl_label(hd_block, sleeve_ctl)
!!      subroutine read_FEM_sleeve_control(hd_block, sleeve_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(FEM_sleeve_control), intent(inout) :: sleeve_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_FEM_sleeve_control(sleeve_ctl, c_buf)
!!        type(FEM_sleeve_control), intent(in) :: sleeve_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine dealloc_ctl_data_FEM_sleeve(sleeve_ctl)
!!      subroutine copy_FEM_sleeve_control(org_sleeve_c, new_sleeve_c)
!!        type(FEM_sleeve_control), intent(in) :: org_sleeve_c
!!        type(FEM_sleeve_control), intent(inout) :: new_sleeve_c
!!
!! ------------------------------------------------------------------
!!      Example of control parameters
!!
!!    begin FEM_sleeve_ctl
!!!!         sleeve_extension_mode: 
!!!!             element_count, sleeve_length, vector_trace
!!      sleeve_extension_mode        element_count
!!      sleeve_level_ctl              2
!!      sleeve_size_ctl               2
!!      reference_vector_ctl        magnetic_field
!!    end FEM_sleeve_ctl
!! ------------------------------------------------------------------
!!@endverbatim
!!
      module t_ctl_data_FEM_sleeve_size
!
      use m_precision
      use t_control_array_character
      use t_control_array_integer
      use t_control_array_real
!
      implicit  none
!
!
!>      Structure of Sleeve size controls
      type FEM_sleeve_control
!>        Control block name
        character(len = kchara) :: block_name = 'FEM_sleeve_ctl'
!>        Structure of Sleeve extension mode
        type(read_character_item) :: sleeve_extension_mode_ctl
!>        Structure of number of sleeve level
        type(read_integer_item) ::   sleeve_level_ctl
!>        Structure of number of sleeve size in hysocal space
        type(read_real_item) ::      sleeve_size_ctl
!>        Structure of reference vector field for sleeve extension
        type(read_character_item) :: ref_vector_ctl
!
        logical :: flag_FEM_sleeve_ctl = .FALSE.
      end type FEM_sleeve_control
!
!   file and domain controls
!
      character(len=kchara), parameter, private                         &
     &       :: hd_sleeve_extension_mode =   'sleeve_extension_mode'
      character(len=kchara), parameter, private                         &
     &       :: hd_sleeve_level =            'sleeve_level_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_sleeve_size =             'sleeve_size_ctl'
      character(len=kchara), parameter, private                         &
     &       :: hd_reference_vector =        'reference_vector_ctl'
!
      integer(kind = kint), parameter, private                          &
     &       :: maxlen = max(len_trim(hd_sleeve_extension_mode),        &
     &                       len_trim(hd_sleeve_level),                 &
     &                       len_trim(hd_sleeve_size),                  &
     &                       len_trim(hd_reference_vector))
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine read_FEM_sleeve_control(hd_block, sleeve_ctl, c_buf)
!
      use m_machine_parameter
      use t_read_control_elements
      use skip_comment_f
!
      character(len=kchara), intent(in) :: hd_block
!
      type(FEM_sleeve_control), intent(inout) :: sleeve_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(sleeve_ctl%flag_FEM_sleeve_ctl) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
!
        call read_integer_ctl_type                                      &
     &     (c_buf, hd_sleeve_level, sleeve_ctl%sleeve_level_ctl)
        call read_real_ctl_type                                         &
     &     (c_buf, hd_sleeve_size,  sleeve_ctl%sleeve_size_ctl)
!
        call read_chara_ctl_type(c_buf, hd_sleeve_extension_mode,       &
     &      sleeve_ctl%sleeve_extension_mode_ctl)
        call read_chara_ctl_type(c_buf, hd_reference_vector,            &
     &      sleeve_ctl%ref_vector_ctl)
       end do
       sleeve_ctl%flag_FEM_sleeve_ctl = .TRUE.
!
      end subroutine read_FEM_sleeve_control
!
!  ---------------------------------------------------------------------
!
      subroutine write_FEM_sleeve_control(sleeve_ctl, c_buf)
!
      use m_machine_parameter
      use t_read_control_elements
      use write_control_elements
!
      type(FEM_sleeve_control), intent(in) :: sleeve_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(sleeve_ctl%flag_FEM_sleeve_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       sleeve_ctl%block_name)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    sleeve_ctl%sleeve_extension_mode_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &    sleeve_ctl%sleeve_level_ctl)
      call write_real_ctl_type(c_buf%id_file, c_buf%level, maxlen,      &
     &    sleeve_ctl%sleeve_size_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &    sleeve_ctl%ref_vector_ctl)
!
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      sleeve_ctl%block_name)
!
      end subroutine write_FEM_sleeve_control
!
!  ---------------------------------------------------------------------
!
      subroutine init_FEM_sleeve_ctl_label(hd_block, sleeve_ctl)
!
      character(len=kchara), intent(in) :: hd_block
      type(FEM_sleeve_control), intent(inout) :: sleeve_ctl
!
!
      sleeve_ctl%block_name = hd_block
!
      call init_int_ctl_item_label(hd_sleeve_level,                     &
     &                             sleeve_ctl%sleeve_level_ctl)
      call init_real_ctl_item_label(hd_sleeve_size,                     &
     &                             sleeve_ctl%sleeve_size_ctl)
!
      call init_chara_ctl_item_label(hd_sleeve_extension_mode,          &
     &                            sleeve_ctl%sleeve_extension_mode_ctl)
      call init_chara_ctl_item_label(hd_reference_vector,               &
     &                               sleeve_ctl%ref_vector_ctl)
!
      end subroutine init_FEM_sleeve_ctl_label
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_ctl_data_FEM_sleeve(sleeve_ctl)
!
      type(FEM_sleeve_control), intent(inout) :: sleeve_ctl
!
!
      sleeve_ctl%ref_vector_ctl%iflag =        0
      sleeve_ctl%sleeve_size_ctl%iflag =       0
      sleeve_ctl%sleeve_level_ctl%iflag =      0
      sleeve_ctl%sleeve_extension_mode_ctl%iflag =  0
!
      sleeve_ctl%flag_FEM_sleeve_ctl = .FALSE.
!
      end subroutine dealloc_ctl_data_FEM_sleeve
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine copy_FEM_sleeve_control(org_sleeve_c, new_sleeve_c)
!
      type(FEM_sleeve_control), intent(in) :: org_sleeve_c
      type(FEM_sleeve_control), intent(inout) :: new_sleeve_c
!
!
      call copy_chara_ctl(org_sleeve_c%ref_vector_ctl,                  &
     &                    new_sleeve_c%ref_vector_ctl)
!
      call copy_chara_ctl(org_sleeve_c%sleeve_extension_mode_ctl,       &
     &                    new_sleeve_c%sleeve_extension_mode_ctl)
      call copy_integer_ctl(org_sleeve_c%sleeve_level_ctl,              &
     &                      new_sleeve_c%sleeve_level_ctl)
      call copy_real_ctl(org_sleeve_c%sleeve_size_ctl,                  &
     &                   new_sleeve_c%sleeve_size_ctl)
!
      new_sleeve_c%block_name = org_sleeve_c%block_name
      new_sleeve_c%flag_FEM_sleeve_ctl                                  &
     &                        = org_sleeve_c%flag_FEM_sleeve_ctl
!
      end subroutine copy_FEM_sleeve_control
!
!  ---------------------------------------------------------------------
!
      end module  t_ctl_data_FEM_sleeve_size
