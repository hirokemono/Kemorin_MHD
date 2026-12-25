!>@file   t_control_data_masking.f90
!!@brief  module t_control_data_masking
!!
!!@author H. Matsui
!!@date Programmed in 2006
!
!> @brief control data for data masking
!!
!!@verbatim
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      subroutine init_masking_ctl_label(hd_block, mask_ctl)
!!      subroutine read_masking_ctl_data(hd_block, mask_ctl, c_buf)
!!      subroutine read_masking_ctl_items(mask_ctl, c_buf)
!!        character(len = kchara), intent(in) :: hd_block
!!  `     type(masking_by_field_ctl), intent(inout) :: mask_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_masking_ctl_data(mask_ctl, c_buf)
!!      subroutine write_masking_ctl_items(mask_ctl, c_buf)
!!        type(masking_by_field_ctl), intent(in) :: mask_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine dealloc_masking_ctl_flags(mask_ctl)
!!        type(masking_by_field_ctl), intent(inout) :: mask_ctl
!!
!!      subroutine dup_masking_ctl_data(org_mask_c, new_mask_c)
!!        type(masking_by_field_ctl), intent(in) :: org_mask_c
!!        type(masking_by_field_ctl), intent(inout) :: new_mask_c
!!
!!      subroutine add_mask_field_to_fld_ctl(mask_ctl, field_ctl)
!!        type(masking_by_field_ctl), intent(in) :: mask_ctl
!!        type(ctl_array_c3), intent(inout) :: field_ctl
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      begin masking_control
!!        masking_type         field or geometry
!!        masking_field        magnetic_field
!!        masking_component    magnitude
!!        array masking_range      1
!!          masking_range       0.5    0.8
!!          ...
!!        end array masking_range
!!      end masking_control
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module t_control_data_masking
!
      use m_precision
      use calypso_mpi
!
      use m_machine_parameter
      use t_read_control_elements
      use t_control_array_character
      use t_control_array_real2
      use skip_comment_f
!
      implicit  none
!
!>      structure for maksing control
      type masking_by_field_ctl
!>        Block name
        character(len=kchara) :: block_name = 'masking_control'
!
!>        Mask type control
        type(read_character_item) :: mask_type_ctl
!>        Reference field name for masking
        type(read_character_item) :: field_name_ctl
!>        Reference componenet name for masking
        type(read_character_item) :: component_ctl
!>        Range for masking
        type(ctl_array_r2) ::       mask_range_ctl
!         read flag for control
        logical :: flag_mask_ctl = .FALSE.
      end type masking_by_field_ctl
!
!     4th level for masking
!
      character(len=kchara), parameter, private                         &
     &                      :: hd_masking_type = 'masking_type'
      character(len=kchara), parameter, private                         &
     &                      :: hd_masking_field = 'masking_field'
      character(len=kchara), parameter, private                         &
     &                      :: hd_masking_comp = 'masking_component'
!
      character(len=kchara), parameter, private                         &
     &                      :: hd_masking_range = 'masking_range'
!
      integer(kind = kint), parameter, private                          &
     &                      :: maxlen = max(len_trim(hd_masking_type),  &
     &                                      len_trim(hd_masking_field), &
     &                                      len_trim(hd_masking_comp))
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine read_masking_ctl_data(hd_block, mask_ctl, c_buf)
!
      character(len = kchara), intent(in) :: hd_block
!
      type(masking_by_field_ctl), intent(inout) :: mask_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(mask_ctl%flag_mask_ctl) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_masking_ctl_items(mask_ctl, c_buf)
      end do
      mask_ctl%flag_mask_ctl = .TRUE.
!
      end subroutine read_masking_ctl_data
!
!  ---------------------------------------------------------------------
!
      subroutine write_masking_ctl_data(mask_ctl, c_buf)
!
      use write_control_elements
!
      type(masking_by_field_ctl), intent(in) :: mask_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(mask_ctl%flag_mask_ctl .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       mask_ctl%block_name)
      call write_masking_ctl_items(mask_ctl, c_buf)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      mask_ctl%block_name)
!
      end subroutine write_masking_ctl_data
!
!  ---------------------------------------------------------------------
!
      subroutine init_masking_ctl_label(hd_block, mask_ctl)
!
      character(len = kchara), intent(in) :: hd_block
      type(masking_by_field_ctl), intent(inout) :: mask_ctl
!
!
      mask_ctl%block_name = hd_block
!
      call init_chara_ctl_item_label(hd_masking_type,                   &
     &                               mask_ctl%mask_type_ctl)
      call init_chara_ctl_item_label(hd_masking_field,                  &
     &                               mask_ctl%field_name_ctl)
      call init_chara_ctl_item_label(hd_masking_comp,                   &
     &                               mask_ctl%component_ctl)
      call init_r2_ctl_array_label(hd_masking_range,                    &
     &                             mask_ctl%mask_range_ctl)
!
      end subroutine init_masking_ctl_label
!
!  ---------------------------------------------------------------------
!
      subroutine read_masking_ctl_items(mask_ctl, c_buf)
!
      type(masking_by_field_ctl), intent(inout) :: mask_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call read_chara_ctl_type(c_buf, hd_masking_type,                  &
     &                         mask_ctl%mask_type_ctl)
      call read_chara_ctl_type(c_buf, hd_masking_field,                 &
     &                         mask_ctl%field_name_ctl)
      call read_chara_ctl_type(c_buf, hd_masking_comp,                  &
     &                         mask_ctl%component_ctl)
      call read_control_array_r2(c_buf%id_file, hd_masking_range,       &
     &                           mask_ctl%mask_range_ctl, c_buf)
!
      end subroutine read_masking_ctl_items
!
!  ---------------------------------------------------------------------
!
      subroutine write_masking_ctl_items(mask_ctl, c_buf)
!
      use write_control_elements
!
      type(masking_by_field_ctl), intent(in) :: mask_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          mask_ctl%mask_type_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          mask_ctl%field_name_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          mask_ctl%component_ctl)
!
      call write_control_array_r2(c_buf%id_file, c_buf%level,           &
     &                            mask_ctl%mask_range_ctl)
!
      end subroutine write_masking_ctl_items
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine dealloc_masking_ctl_flags(mask_ctl)
!
      type(masking_by_field_ctl), intent(inout) :: mask_ctl
!
!
      mask_ctl%mask_type_ctl%iflag =  0
      mask_ctl%field_name_ctl%iflag = 0
      mask_ctl%component_ctl%iflag =  0
!
      call dealloc_control_array_r2(mask_ctl%mask_range_ctl)
      mask_ctl%mask_range_ctl%num =  0
      mask_ctl%mask_range_ctl%icou = 0
!
      mask_ctl%flag_mask_ctl =      .FALSE.
!
      end subroutine dealloc_masking_ctl_flags
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine dup_masking_ctl_data(org_mask_c, new_mask_c)
!
      type(masking_by_field_ctl), intent(in) :: org_mask_c
      type(masking_by_field_ctl), intent(inout) :: new_mask_c
!
!
      new_mask_c%block_name =    org_mask_c%block_name
      new_mask_c%flag_mask_ctl = org_mask_c%flag_mask_ctl
!
      call copy_chara_ctl(org_mask_c%mask_type_ctl,                     &
     &                    new_mask_c%mask_type_ctl)
      call copy_chara_ctl(org_mask_c%field_name_ctl,                    &
     &                    new_mask_c%field_name_ctl)
      call copy_chara_ctl(org_mask_c%component_ctl,                     &
     &                    new_mask_c%component_ctl)
      call dup_control_array_r2(org_mask_c%mask_range_ctl,              &
     &                    new_mask_c%mask_range_ctl)
!
      end subroutine dup_masking_ctl_data
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine add_mask_field_to_fld_ctl(mask_ctl, field_ctl)
!
      use t_control_array_character3
      use add_nodal_fields_ctl
!
      type(masking_by_field_ctl), intent(in) :: mask_ctl
      type(ctl_array_c3), intent(inout) :: field_ctl
!
!
      if(mask_ctl%field_name_ctl%iflag .eq. 0) return
      call add_viz_name_ctl                                             &
     &   (mask_ctl%field_name_ctl%charavalue, field_ctl)
!
      end subroutine add_mask_field_to_fld_ctl
!
!  ---------------------------------------------------------------------
!
      end module t_control_data_masking
