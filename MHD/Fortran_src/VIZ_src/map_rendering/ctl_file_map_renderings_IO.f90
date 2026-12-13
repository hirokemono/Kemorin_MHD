!>@file   ctl_file_map_renderings_IO.f90
!!@brief  module ctl_file_map_renderings_IO
!!
!!@date  Programmed by H.Matsui in May, 2006
!
!>@brief control data for cross sections
!!
!!@verbatim
!!      subroutine read_files_4_map_ctl(id_control, hd_block,           &
!!     &                                map_ctls, c_buf, error_file)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len = kchara), intent(inout) :: file_name
!!        type(map_rendering_controls), intent(inout) :: map_ctls
!!        type(map_ctl), intent(inout) :: map_ctl_struct
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!      subroutine write_files_4_map_ctl                                &
!!     &         (id_control, hd_block, map_ctls, level)
!!        integer(kind = kint), intent(in) :: id_control
!!        character(len = kchara), intent(in) :: file_name
!!        character(len=kchara), intent(in) :: hd_block
!!        type(map_rendering_controls), intent(in) :: map_ctls
!!        type(map_ctl), intent(in) :: map_ctl_struct
!!        integer(kind = kint), intent(inout) :: level
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!    array map_rendering_ctl
!!      file   map_rendering_ctl   'ctl_map_cmb'
!!    end array map_rendering_ctl
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module ctl_file_map_renderings_IO
!
      use m_precision
!
      use m_machine_parameter
      use t_control_data_4_map
      use t_control_data_maps
!
      implicit  none
!
!
      character(len=kchara), parameter, private                         &
     &             :: hd_map_rendering = 'map_rendering_ctl'
!
!   --------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine read_files_4_map_ctl(id_control, hd_block,             &
     &                                map_ctls, c_buf)
!
      use t_read_control_elements
      use ctl_data_section_IO
      use skip_comment_f
      use write_control_elements
      use ctl_data_map_render_IO_wrap
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
!
      type(map_rendering_controls), intent(inout) :: map_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: n_append
!
      if(check_array_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(allocated(map_ctls%map_ctl_struct)) return
      map_ctls%num_map_ctl = 0
      call alloc_map_ctl_stract(map_ctls)
!
      do
        call load_one_line_from_control(id_control, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_array_flag(c_buf, hd_block)) exit
!
        if(check_file_flag(c_buf, hd_block)                             &
     &      .or. check_begin_flag(c_buf, hd_block)) then
          n_append = map_ctls%num_map_ctl
          call append_map_render_control(n_append, hd_block, map_ctls)
!
          call sel_read_ctl_map_rendering                               &
     &       (map_ctls%num_map_ctl, id_control, hd_block,               &
     &        map_ctls%fname_map_ctl(map_ctls%num_map_ctl),             &
     &        map_ctls%map_ctl_struct(map_ctls%num_map_ctl), c_buf)
          if(c_buf%error_file) return
        end if
      end do
!
      end subroutine read_files_4_map_ctl
!
!   --------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine write_files_4_map_ctl(id_control, hd_block,            &
     &                                 map_ctls, c_buf)
!
      use write_control_elements
      use ctl_data_map_render_IO_wrap
!
      integer(kind = kint), intent(in) :: id_control
      character(len=kchara), intent(in) :: hd_block
      type(map_rendering_controls), intent(in) :: map_ctls
      type(buffer_for_control), intent(inout)  :: c_buf
!
      integer(kind = kint) :: i
!
!
      if(map_ctls%num_map_ctl .le. 0) return
      c_buf%level = write_array_flag_for_ctl(id_control,                &
     &                                       c_buf%level, hd_block)
!
      do i = 1, map_ctls%num_map_ctl
        write(*,'(3a,i4)', ADVANCE='NO') '!  ', trim(hd_block),         &
     &                                     ' No. ', i
        call sel_write_ctl_map_rendering(i, id_control, hd_block,       &
     &      map_ctls%fname_map_ctl(i), map_ctls%map_ctl_struct(i),      &
     &      c_buf)
      end do
!
      c_buf%level = write_end_array_flag_for_ctl(id_control,            &
     &                                           c_buf%level, hd_block)
!
      end subroutine write_files_4_map_ctl
!
!   --------------------------------------------------------------------
!
      end module ctl_file_map_renderings_IO
