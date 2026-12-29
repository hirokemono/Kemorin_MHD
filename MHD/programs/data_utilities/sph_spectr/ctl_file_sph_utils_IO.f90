!>@file   ctl_file_sph_utils_IO.f90
!!@brief  module ctl_file_sph_utils_IO
!!
!!@author H. Matsui
!!@date Programmed in Aug., 2011
!
!> @brief Control file IO for spectr data utilities
!!
!!@verbatim
!!      subroutine read_control_data_sph_utils(file_name, spu_ctl)
!!        character(len=kchara), intent(in) :: file_name
!!        type(spherical_spectr_data_util_ctl), intent(inout) :: spu_ctl
!!      subroutine write_control_data_sph_utils(file_name, spu_ctl)
!!        character(len=kchara), intent(in) :: file_name
!!        type(spherical_spectr_data_util_ctl), intent(in) :: spu_ctl
!!@endverbatim
!
      module ctl_file_sph_utils_IO
!
      use m_precision
      use m_constants
      use m_machine_parameter
      use t_ctl_data_4_sph_utils
      use t_read_control_elements
      use skip_comment_f
!
      implicit  none
!
      integer (kind = kint), parameter, private :: id_control_file = 13
!
!   Top level
!
      character(len=kchara), parameter, private                         &
     &                    :: hd_sph_trans_ctl = 'spherical_transform'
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
      call init_sph_utils_control_data(hd_sph_trans_ctl, spu_ctl)
      call init_buffer_for_control(id_control_file,                     &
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
        if(spu_ctl%flag_sph_spec_util_ctl) exit
      end do
      close(c_buf1%id_file)
!
      if(c_buf1%iend .gt. 0) spu_ctl%flag_sph_spec_util_ctl = .TRUE.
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
      call init_buffer_for_control(id_control_file,                     &
     &                             file_name, izero, c_buf1)
      if(check_file_exist(c_buf1%file_name)) then
        write(*,*) 'File ', trim(c_buf1%file_name), ' exist. Continue?'
        read(*,*)
      end if
!
      write(*,*) 'Write control file: ', trim(c_buf1%file_name)
      open (c_buf1%id_file, file = c_buf1%file_name)
      call write_sph_utils_control_data(spu_ctl, c_buf1)
      close(c_buf1%id_file)
!
      end subroutine write_control_data_sph_utils
!
! -----------------------------------------------------------------------
!
      end module ctl_file_sph_utils_IO
