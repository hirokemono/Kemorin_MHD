!>@file  control_block_IO_select.F90
!!       module control_block_IO_select
!!
!!@author H. Matsui
!!@date   Programmed in Dec. 2026
!
!> @brief Constrol block IO selector
!!        between current file or external file
!!
!!@verbatim
!!      subroutine select_read_control_block(id_ctl, hd_block,          &
!!     &                                     file_name, ctl_item_c,     &
!!     &                                     c_buf, error_file,         &
!!     &                                     read_ext_control_file,     &
!!     &                                     read_current_control)
!!      subroutine read_external_control_file(id_ctl, file_name,        &
!!     &                                    hd_block, ctl_item_c, c_buf,&
!!     &                                    read_current_control,       &
!!     &                                    exit_block_flag)
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: file_name
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len = kchara), intent(inout) :: file_name
!!        type(c_ptr), intent(inout) :: ctl_item_c
!!        type(buffer_for_control), intent(inout) :: c_buf
!!        logical, intent(inout) :: error_file
!!        interface
!!          subroutine read_ext_control_file(id_new, file_name,         &
!!       &                                   hd_block, ctl_item_c, c_buf)
!!            use iso_c_binding
!!            use m_precision
!!            use t_read_control_elements
!!            integer(kind = kint), intent(in) :: id_new
!!            character(len = kchara), intent(in) :: file_name
!!            character(len = kchara), intent(in) :: hd_block
!!            type(c_ptr), intent(inout) :: ctl_item_c
!!            type(buffer_for_control), intent(inout)  :: c_buf
!!          end subroutine read_ext_control_file
!!          subroutine read_current_control(id_ctl, hd_block,           &
!!       &                                  ctl_item_c, c_buf)
!!            use iso_c_binding
!!            use m_precision
!!            use t_read_control_elements
!!            integer(kind = kint), intent(in) :: id_ctl
!!            character(len = kchara), intent(in) :: hd_block
!!            type(c_ptr), intent(inout) ::          ctl_item_c
!!            type(buffer_for_control), intent(inout)  :: c_buf
!!          end subroutine read_current_control
!!          logical function exit_block_flag(ctl_item_c)
!!            use iso_c_binding
!!            type(c_ptr), intent(in) :: ctl_item_c
!!          end function exit_block_flag
!!        end interface
!!
!!      subroutine read_control_block_loop(id_ctl, hd_block,            &
!!     &                                   ctl_item_c, c_buf,           &
!!     &                                   read_control_block_items,    &
!!     &                                   set_exit_block_flag,         &
!!     &                                   exit_block_flag)
!!        integer(kind = kint), intent(in) ::         id_ctl
!!        character(len=kchara), intent(in) ::        hd_block
!!        type(c_ptr), intent(inout) ::               ctl_item_c
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        interface
!!          subroutine read_control_block_items(id_ctl,                 &
!!       &                                      ctl_item_c, c_buf)
!!            use iso_c_binding
!!            use m_precision
!!            use t_read_control_elements
!!            integer(kind = kint), intent(in) ::         id_ctl
!!            type(c_ptr), intent(inout) ::               ctl_item_c
!!            type(buffer_for_control), intent(inout)  :: c_buf
!!          end subroutine read_control_block_items
!!          subroutine set_exit_block_flag(flag, ctl_item_c)
!!            use iso_c_binding
!!            type(c_ptr), intent(in) :: ctl_item_c
!!            logical, intent(in) :: flag
!!          end subroutine set_exit_block_flag
!!          logical function exit_block_flag(ctl_item_c)
!!            use iso_c_binding
!!            type(c_ptr), intent(in) :: ctl_item_c
!!          end function exit_block_flag
!!        end interface
!!
!!      subroutine select_write_control_block                           &
!!     &         (id_ctl, hd_block, file_name, ctl_item_c,              &
!!     &          write_ext_control_file, write_control_block, level)
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len = kchara), intent(in) :: file_name
!!        type(c_ptr), intent(in) ::             ctl_item_c
!!        integer(kind = kint), intent(inout) :: level
!!        interface
!!          subroutine write_ext_control_file(id_new, hd_block,         &
!!       &                                    file_name, ctl_item_c)
!!            use iso_c_binding
!!            use m_precision
!!            integer(kind = kint), intent(in) ::    id_new
!!            character(len = kchara), intent(in) :: file_name
!!            character(len = kchara), intent(in) :: hd_block
!!            type(c_ptr), intent(in) ::             ctl_item_c
!!          end subroutine write_ext_control_file
!!          subroutine write_control_block(id_ctl, hd_block,            &
!!       &                                 ctl_item_c, level)
!!            use iso_c_binding
!!            use m_precision
!!            integer(kind = kint), intent(in) ::    id_ctl
!!            character(len = kchara), intent(in) :: hd_block
!!            type(c_ptr), intent(in) ::             ctl_item_c
!!            integer(kind = kint), intent(inout) :: level
!!          end subroutine write_control_block
!!        end interface
!!      subroutine write_external_control_file(id_ctl, hd_block,        &
!!     &                                       file_name, ctl_item_c,   &
!!     &                                       write_control_block)
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len = kchara), intent(in) :: file_name
!!        type(c_ptr), intent(in) ::             ctl_item_c
!!        interface
!!          subroutine write_control_block(id_ctl, hd_block,            &
!!       &                                 ctl_item_c, level)
!!            use iso_c_binding
!!            use m_precision
!!            integer(kind = kint), intent(in) ::    id_ctl
!!            character(len = kchara), intent(in) :: hd_block
!!            type(c_ptr), intent(in) ::             ctl_item_c
!!            integer(kind = kint), intent(inout) :: level
!!          end subroutine write_control_block
!!        end interface
!!@endverbatim
!!
!      ctl_item_c = c_loc(kernel_ctl)
!      call sel_read_LIC_kernel_ctl_file(id_control, hd_block,     &
!     &          file_name, c_loc(kernel_ctl), c_buf, error_file,
!     &          read_LIC_kernel_control_file, read_current_control)
!
      module control_block_IO_select
!
      use iso_c_binding
      use m_precision
      use t_read_control_elements
!
      implicit none
!
!   --------------------------------------------------------------------
!
      contains
!
!   --------------------------------------------------------------------
!
      subroutine select_read_control_block(id_ctl, hd_block,            &
     &                                     file_name, ctl_item_c,       &
     &                                     c_buf, error_file,           &
     &                                     read_ext_control_file,       &
     &                                     read_current_control)
!
      use m_precision
      use write_control_elements
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      character(len = kchara), intent(inout) :: file_name
      type(c_ptr), intent(inout) :: ctl_item_c
      type(buffer_for_control), intent(inout)  :: c_buf
      logical, intent(inout) :: error_file
!
!
! Define the signature of the passed subroutine
      interface
        subroutine read_ext_control_file(id_new, file_name,             &
     &                                   hd_block, ctl_item_c, c_buf)
          use iso_c_binding
          use m_precision
          use t_read_control_elements
          integer(kind = kint), intent(in) :: id_new
          character(len = kchara), intent(in) :: file_name
          character(len = kchara), intent(in) :: hd_block
          type(c_ptr), intent(inout) ::          ctl_item_c
          type(buffer_for_control), intent(inout)  :: c_buf
        end subroutine read_ext_control_file
!
        subroutine read_current_control(id_ctl, hd_block,               &
     &                                  ctl_item_c, c_buf)
          use iso_c_binding
          use m_precision
          use t_read_control_elements
          integer(kind = kint), intent(in) :: id_ctl
          character(len = kchara), intent(in) :: hd_block
          type(c_ptr), intent(inout) ::          ctl_item_c
          type(buffer_for_control), intent(inout)  :: c_buf
        end subroutine read_current_control
      end interface
!
!
      if(check_file_flag(c_buf, hd_block)) then
        file_name = third_word(c_buf)
!
        call write_one_ctl_file_message(hd_block, c_buf%level,          &
     &                                  file_name, error_file)
        if(error_file) return
        call read_ext_control_file((id_ctl+2), file_name, hd_block,     &
     &                             ctl_item_c, c_buf)
      else if(check_begin_flag(c_buf, hd_block)) then
        file_name = 'NO_FILE'
!
        call write_included_message(hd_block, c_buf%level)
        call read_current_control(id_ctl, hd_block,                     &
     &                            ctl_item_c, c_buf)
      end if
!
      end subroutine select_read_control_block
!
!   --------------------------------------------------------------------
!
      subroutine read_external_control_file(id_ctl, file_name,          &
     &                                    hd_block, ctl_item_c, c_buf,  &
     &                                    read_current_control,         &
     &                                    exit_block_flag)
!
      use m_precision
      use skip_comment_f
      use t_read_control_elements
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: file_name
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) ::          ctl_item_c
      type(buffer_for_control), intent(inout) :: c_buf
!
! Define the signature of the passed subroutine
      interface
        subroutine read_current_control(id_ctl, hd_block,               &
     &                                  ctl_item_c, c_buf)
          use iso_c_binding
          use m_precision
          use t_read_control_elements
          integer(kind = kint), intent(in) :: id_ctl
          character(len = kchara), intent(in) :: hd_block
          type(c_ptr) :: ctl_item_c
          type(buffer_for_control), intent(inout)  :: c_buf
        end subroutine read_current_control
!
        logical function exit_block_flag(ctl_item_c)
          use iso_c_binding
          type(c_ptr), intent(in) :: ctl_item_c
        end function exit_block_flag
      end interface
!
!
      c_buf%level = c_buf%level + 1
      open(id_ctl, file=file_name, status='old')
      do
        call load_one_line_from_control(id_ctl, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
!
        call read_current_control(id_ctl, hd_block, ctl_item_c, c_buf)
        if(exit_block_flag(ctl_item_c)) exit
      end do
      close(id_ctl)
!
      c_buf%level = c_buf%level - 1
!
      end subroutine read_external_control_file
!
!   --------------------------------------------------------------------
!
      subroutine read_control_block_loop(id_ctl, hd_block,              &
     &                                   ctl_item_c, c_buf,             &
     &                                   read_control_block_items,      &
     &                                   set_exit_block_flag,           &
     &                                   exit_block_flag)
!
      use ctl_data_platforms_IO
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: ctl_item_c
!
      interface
        subroutine read_control_block_items(id_ctl,                     &
     &                                      ctl_item_c, c_buf)
          use iso_c_binding
          use m_precision
          use t_read_control_elements
          integer(kind = kint), intent(in) ::         id_ctl
          type(buffer_for_control), intent(inout)  :: c_buf
          type(c_ptr) :: ctl_item_c
        end subroutine read_control_block_items
!
        subroutine set_exit_block_flag(flag, ctl_item_c)
          use iso_c_binding
          logical, intent(in) :: flag
          type(c_ptr) :: ctl_item_c
        end subroutine set_exit_block_flag
!
        logical function exit_block_flag(ctl_item_c)
          use iso_c_binding
          type(c_ptr) :: ctl_item_c
        end function exit_block_flag
      end interface
!
!
      if(exit_block_flag(ctl_item_c)) return
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      do
        call load_one_line_from_control(id_ctl, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_block_items(id_ctl, ctl_item_c, c_buf)
      end do
      call set_exit_block_flag(.TRUE., ctl_item_c)
!
      end subroutine read_control_block_loop
!
!   --------------------------------------------------------------------
!   --------------------------------------------------------------------
!
      subroutine select_write_control_block                             &
     &         (id_ctl, hd_block, file_name, ctl_item_c,                &
     &          write_ext_control_file, write_control_block, level)
!
      use m_precision
      use write_control_elements
      use skip_comment_f
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      character(len = kchara), intent(in) :: file_name
      type(c_ptr), intent(in) ::             ctl_item_c
!
      integer(kind = kint), intent(inout) :: level
!
      interface
        subroutine write_ext_control_file(id_new, hd_block,             &
     &                                    file_name, ctl_item_c)
          use iso_c_binding
          use m_precision
          integer(kind = kint), intent(in) ::    id_new
          character(len = kchara), intent(in) :: file_name
          character(len = kchara), intent(in) :: hd_block
          type(c_ptr), intent(in) ::             ctl_item_c
        end subroutine write_ext_control_file
!
        subroutine write_control_block(id_ctl, hd_block,                &
     &                                 ctl_item_c, level)
          use iso_c_binding
          use m_precision
          integer(kind = kint), intent(in) ::    id_ctl
          character(len = kchara), intent(in) :: hd_block
          type(c_ptr), intent(in) ::             ctl_item_c
          integer(kind = kint), intent(inout) :: level
        end subroutine write_control_block
      end interface
!
!
      if(no_file_flag(file_name)) then
        call write_control_block(id_ctl, hd_block, ctl_item_c, level)
      else if(id_ctl .eq. id_monitor) then
        write(*,'(4a)') '!  ', trim(hd_block),                          &
     &           ' should be written to file ... ', trim(file_name)
        call write_control_block(id_ctl, hd_block, ctl_item_c, level)
      else
        write(*,'(3a)') trim(hd_block),                                 &
     &           ' is written to file ... ', trim(file_name)
        call write_file_name_for_ctl_line(id_ctl, level,                &
     &                                    hd_block, file_name)
        call write_ext_control_file((id_ctl+2), hd_block,               &
     &                              file_name, ctl_item_c)
      end if
!
      end subroutine select_write_control_block
!
!   --------------------------------------------------------------------
!
      subroutine write_external_control_file(id_ctl, hd_block,          &
     &                                       file_name, ctl_item_c,     &
     &                                       write_control_block)
!
      use m_precision
      use delete_data_files
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      character(len = kchara), intent(in) :: file_name
      type(c_ptr), intent(in) ::             ctl_item_c
!
! Define the signature of the passed subroutine
      interface
        subroutine write_control_block(id_ctl, hd_block,                &
     &                                 ctl_item_c, level)
          use iso_c_binding
          use m_precision
          integer(kind = kint), intent(in) ::    id_ctl
          character(len = kchara), intent(in) :: hd_block
          type(c_ptr), intent(in) ::             ctl_item_c
          integer(kind = kint), intent(inout) :: level
        end subroutine write_control_block
      end interface
!
      integer(kind = kint) :: level
!
      if(check_file_exist(file_name)) then
        write(*,*) 'File ', trim(file_name), ' exist. Continue?'
        read(*,*)
      end if
!
      level = 0
      open(id_ctl, file = file_name)
      call write_control_block(id_ctl, hd_block, ctl_item_c, level)
      close(id_ctl)
!
      end subroutine write_external_control_file
!
! -----------------------------------------------------------------------
!
      end module control_block_IO_select
