!>@file   ctl_file_sph_data_utils_IO.f90
!!@brief  module ctl_file_sph_data_utils_IO
!!
!!@author H. Matsui
!!@date   Programmed  H. Matsui in Apr., 2010
!
!>@brief  control data to take difference of psectr data
!!
!!@verbatim
!!      subroutine load_control_file_sph_util(control_file_name, ctl)
!!        character(len=kchara), intent(in) :: control_file_name
!!        type(spectr_data_util_ctl), intent(inout) :: ctl
!!      subroutine save_control_file_sph_util(control_file_name, ctl)
!!        character(len=kchara), intent(in) :: control_file_name
!!        type(spectr_data_util_ctl), intent(in) :: ctl
!!
!!  begin spectr_dat_util_ctl
!!    begin data_files_def
!!    begin time_step_ctl
!!
!!    begin file_definition
!!      org_sprctr_prefix        'flux_overline/spectr'
!!      sub_sprctr_prefix        'flux_barbar/spectr'
!!      out_sprctr_prefix        'direct_est/spectr'
!!
!!      org_sprctr_format        'merged_gz'
!!      sub_sprctr_format        'merged_gz'
!!      out_sprctr_format        'merged_gz'
!!    end file_definition
!!
!!    begin rename_field_ctl
!!      array field_to_rename   2
!!        field_to_rename     heat_flux    SGS_heat_flux
!!        field_to_rename     inertia      SGS_inertia
!!      end array field_to_rename
!!    end begin rename_field_ctl
!!  end spectr_dat_util_ctl
!!
!!@endverbatim
!
      module ctl_file_sph_data_utils_IO
!
      use m_precision
      use m_constants
!
      use t_read_control_elements
      use t_ctl_data_4_platforms
      use t_ctl_data_4_time_steps
      use t_control_array_character
      use t_ctl_data_sph_data_utils
!
      integer(kind = kint), parameter, private                          &
     &                     :: control_file_code = 11
!
      character(len=kchara), parameter, private                         &
     &       :: hd_control_d_sph = 'spectr_dat_util_ctl'
!
      private :: read_control_file_sph_util
      private :: write_control_file_sph_util
!
! -------------------------------------------------------------------
!
      contains
!
! -------------------------------------------------------------------
!
      subroutine load_control_file_sph_util(control_file_name, ctl)
!
      use calypso_mpi
      use m_error_IDs
!
      character(len=kchara), intent(in) :: control_file_name
      type(spectr_data_util_ctl), intent(inout) :: ctl
!
      type(buffer_for_control) :: c_buf1
!
!
      if(my_rank .eq. 0) then
        call init_buffer_for_control(control_file_code,                 &
     &                               control_file_name, izero, c_buf1)
        call read_control_file_sph_util(ctl, c_buf1)
        if(c_buf1%iend .gt. 0) then
          call calypso_MPI_abort(ierr_file, 'control file is broken')
        end if
      end if
!
      call bcast_spectr_util_control(ctl)
!
!
      end subroutine load_control_file_sph_util
!
! -----------------------------------------------------------------------
!
      subroutine save_control_file_sph_util(control_file_name, ctl)
!
      use calypso_mpi
!
      character(len=kchara), intent(in) :: control_file_name
      type(spectr_data_util_ctl), intent(in) :: ctl
!
      type(buffer_for_control) :: c_buf1
!
!
      if(my_rank .ne. 0) return
      call init_buffer_for_control(control_file_code,                   &
     &                             control_file_name, izero, c_buf1)
      call write_control_file_sph_util(ctl, c_buf1)
!
      end subroutine save_control_file_sph_util
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine read_control_file_sph_util(ctl, c_buf)
!
      type(spectr_data_util_ctl), intent(inout) :: ctl
!
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      call init_spectr_util_control(hd_control_d_sph, ctl)
!
      c_buf%level = c_buf%level + 1
      open(c_buf%id_file, file = c_buf%file_name)
        do
          call load_one_line_from_control                               &
     &       (c_buf%id_file, hd_control_d_sph, c_buf)
          if(c_buf%iend .gt. 0) exit
!
          call read_spectr_util_control(hd_control_d_sph, ctl, c_buf)
          if(ctl%flag_sph_data_util_ctl) exit
        end do
        close(c_buf%id_file)
!
      c_buf%level = c_buf%level - 1
!
      end subroutine read_control_file_sph_util
!
! -----------------------------------------------------------------------
!
      subroutine write_control_file_sph_util(ctl, c_buf)
!
      use delete_data_files
!
      type(spectr_data_util_ctl), intent(in) :: ctl
!
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      if(check_file_exist(c_buf%file_name)) then
        write(*,*) 'File ', trim(c_buf%file_name), ' exist. Continue?'
        read(*,*)
      end if
!
      c_buf%level = c_buf%level + 1
      write(*,*) 'Write control file: ', trim(c_buf%file_name)
      open(c_buf%id_file, file = c_buf%file_name)
      call write_spectr_util_control(ctl, c_buf)
      close(c_buf%id_file)
      c_buf%level = c_buf%level - 1
!
      end subroutine write_control_file_sph_util
!
! -----------------------------------------------------------------------
!
      end module  ctl_file_sph_data_utils_IO
