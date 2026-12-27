!>@file   t_ctl_data_4_screen_pixel.f90
!!@brief  module t_ctl_data_4_screen_pixel
!!
!!@author  H. Matsui
!!@date Programmed in May. 2006
!
!>@brief Control inputs for PVR projection and streo parameter
!!
!!@verbatim
!!      subroutine init_image_size_ctl_label(hd_block, pixel)
!!      subroutine read_image_size_ctl(hd_block, pixel, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(screen_pixel_ctl), intent(inout) :: pixel
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      subroutine write_image_size_ctl(pixel, c_buf)
!!        type(screen_pixel_ctl), intent(in) :: pixel
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!      logical function cmp_screen_pixel_ctl(pixel1, pixel2)
!!        type(screen_pixel_ctl), intent(in) :: pixel1, pixel2
!!      subroutine reset_image_size_ctl(pixel)
!!      subroutine copy_image_size_ctl(org_pixel, new_pixel)
!!        type(screen_pixel_ctl), intent(in) :: org_pixel
!!        type(screen_pixel_ctl), intent(inout) :: new_pixel
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!  Input example
!!
!!     begin image_size_ctl
!!       x_pixel_ctl  640
!!       y_pixel_ctl  480
!!     end image_size_ctl
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!!
!
      module t_ctl_data_4_screen_pixel
!
      use m_precision
!
      use m_constants
      use m_machine_parameter
      use t_read_control_elements
      use t_control_array_integer
!
      implicit  none
!
!
!
!>      Structure of screen resolution
      type screen_pixel_ctl
!>        Control block name
        character(len = kchara) :: block_name = 'image_size_ctl'
!>        Structure of number of horizontal pixels
        type(read_integer_item) :: num_xpixel_ctl
!>        Structure of number of vertical pixels
        type(read_integer_item) :: num_ypixel_ctl
!
!     3rd level for view_transform_define
        logical :: flag_image_size = .FALSE.
      end type screen_pixel_ctl
!
!     4th level for image size
      character(len=kchara), parameter, private                         &
     &             :: hd_x_pixel = 'x_pixel_ctl'
      character(len=kchara), parameter, private                         &
     &             :: hd_y_pixel = 'y_pixel_ctl'
!
      integer(kind = kint), parameter, private                          &
     &             :: maxlen = max(len_trim(hd_x_pixel),                &
     &                             len_trim(hd_y_pixel))
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine read_image_size_ctl(hd_block, pixel, c_buf)
!
      use skip_comment_f
!
      character(len=kchara), intent(in) :: hd_block
!
      type(screen_pixel_ctl), intent(inout) :: pixel
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if (pixel%flag_image_size) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_integer_ctl_type                                      &
     &     (c_buf, hd_x_pixel, pixel%num_xpixel_ctl)
        call read_integer_ctl_type                                      &
     &     (c_buf, hd_y_pixel, pixel%num_ypixel_ctl)
      end do
      pixel%flag_image_size = .TRUE.
!
      end subroutine read_image_size_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine write_image_size_ctl(pixel, c_buf)
!
      use write_control_elements
!
      type(screen_pixel_ctl), intent(in) :: pixel
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      if(pixel%flag_image_size .eqv. .FALSE.) return
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       pixel%block_name)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            pixel%num_xpixel_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            pixel%num_ypixel_ctl)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      pixel%block_name)
!
      end subroutine write_image_size_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine init_image_size_ctl_label(hd_block, pixel)
!
      character(len=kchara), intent(in) :: hd_block
      type(screen_pixel_ctl), intent(inout) :: pixel
!
!
      pixel%block_name = hd_block
      call init_int_ctl_item_label(hd_x_pixel, pixel%num_xpixel_ctl)
      call init_int_ctl_item_label(hd_y_pixel, pixel%num_ypixel_ctl)
!
      end subroutine init_image_size_ctl_label
!
!  ---------------------------------------------------------------------
!
      logical function cmp_screen_pixel_ctl(pixel1, pixel2)
!
      use skip_comment_f
!
      type(screen_pixel_ctl), intent(in) :: pixel1, pixel2
!
      cmp_screen_pixel_ctl = .FALSE.
      if(pixel1%flag_image_size .neqv. pixel2%flag_image_size) return
      if(cmp_no_case(trim(pixel1%block_name),                           &
     &               trim(pixel2%block_name)) .eqv. .FALSE.) return
!
      if(cmp_read_integer_item(pixel1%num_xpixel_ctl,                   &
     &                         pixel2%num_xpixel_ctl)                   &
     &                                          .eqv. .FALSE.) return
      if(cmp_read_integer_item(pixel1%num_ypixel_ctl,                   &
     &                         pixel2%num_ypixel_ctl)                   &
     &                                          .eqv. .FALSE.) return
      cmp_screen_pixel_ctl = .TRUE.
!
      end function cmp_screen_pixel_ctl
!
! ----------------------------------------------------------------------
! ----------------------------------------------------------------------
!
      subroutine reset_image_size_ctl(pixel)
!
      type(screen_pixel_ctl), intent(inout) :: pixel
!
!
      pixel%num_xpixel_ctl%iflag = 0
      pixel%num_ypixel_ctl%iflag = 0
!
      pixel%flag_image_size = .FALSE.
!
      end subroutine reset_image_size_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine copy_image_size_ctl(org_pixel, new_pixel)
!
      type(screen_pixel_ctl), intent(in) :: org_pixel
      type(screen_pixel_ctl), intent(inout) :: new_pixel
!
!
      new_pixel%block_name =      org_pixel%block_name
      new_pixel%flag_image_size = org_pixel%flag_image_size
!
      call copy_integer_ctl(org_pixel%num_xpixel_ctl,                   &
     &                      new_pixel%num_xpixel_ctl)
      call copy_integer_ctl(org_pixel%num_ypixel_ctl,                   &
     &                      new_pixel%num_ypixel_ctl)
!
      end subroutine copy_image_size_ctl
!
! ----------------------------------------------------------------------
!
      end module t_ctl_data_4_screen_pixel
