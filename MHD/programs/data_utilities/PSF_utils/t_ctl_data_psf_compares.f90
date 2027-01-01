!>@file   t_ctl_data_psf_compares.f90
!!@brief  module t_ctl_data_psf_compares
!!
!!@date  Programmed by H.Matsui in Jan., 2021
!
!>@brief control data to compare multiple sectiong data
!!
!!@verbatim
!!      subroutine read_ctl_data_psf_compares                           &
!!     &         (id_control, hd_block, psf_compares, c_buf)
!!      subroutine dealloc_psf_compares_ctl(psf_compares)
!!        type(psf_compare_controls), intent(inout) :: psf_compares
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        type(psf_compare_controls), intent(inout) :: psf_compares
!!
!!      subroutine dup_psf_compare_ctls(ist_org, ist_new, nitem,        &
!!     &                                org_psf_comp_c, new_psf_comp_c)
!!        integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
!!        type(psf_compare_controls), intent(in) :: org_psf_comp_c
!!        type(psf_compare_controls), intent(inout) :: new_psf_comp_c
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!  array compare_surface_file
!!    begin compare_surface_file
!!      begin first_file_ctl
!!        section_file_prefix    'isosurface/iso_w10n'
!!        section_file_format            VTK
!!      end first_file_ctl
!!      begin second_file_ctl
!!        section_file_prefix    'reference/iso_w10n'
!!        section_file_format            VTK_GZ
!!      end second_file_ctl
!!
!!      i_step_surface_ctl      10
!!    difference_limit_ctl    1.0e-9
!!    end compare_surface_file
!!
!!    ...
!!
!!    begin compare_surface_file
!!      ...
!!    end compare_surface_file
!!  end array compare_surface_file
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module t_ctl_data_psf_compares
!
      use m_precision
      use m_constants
      use m_machine_parameter
      use t_read_control_elements
      use t_ctl_data_psf_compare
!
!
!>        Control file name
      character(len = kchara), parameter, private                       &
     &             :: fname_ctl_psf_compare = 'control_compare_psf'
!>        Control file ID
      integer(kind = kint), parameter, private :: id_control = 11
!
      type psf_compare_controls
        integer(kind = kint) :: num_psf_cmp = 0
        character(len=kchara), allocatable :: psf_file_ctls(:)
        type(psf_compare_control), allocatable :: psf_cmp_ctls(:)
!
        integer (kind=kint) :: i_psf_compare_list = 0
      end type psf_compare_controls
!
!   --------------------------------------------------------------------
!
      contains
!
!   --------------------------------------------------------------------
!
      subroutine dealloc_psf_compares_ctl(psf_compares)
!
      type(psf_compare_controls), intent(inout) :: psf_compares
!
      integer(kind = kint) :: i
!
      do i = 1, psf_compares%num_psf_cmp
        call reset_ctl_data_psf_compare(psf_compares%psf_cmp_ctls(i))
      end do
      deallocate(psf_compares%psf_file_ctls)
      deallocate(psf_compares%psf_cmp_ctls)
      psf_compares%i_psf_compare_list = 0
!
      end subroutine dealloc_psf_compares_ctl
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine alloc_psf_compares_ctl(num, psf_compares)
!
      integer(kind = kint), intent(in) :: num
      type(psf_compare_controls), intent(inout) :: psf_compares
!
      integer(kind = kint) :: i
!
!
      psf_compares%num_psf_cmp = num
      allocate(psf_compares%psf_file_ctls(psf_compares%num_psf_cmp))
      allocate(psf_compares%psf_cmp_ctls(psf_compares%num_psf_cmp))
!
      do i = 1, psf_compares%num_psf_cmp
        call reset_ctl_data_psf_compare(psf_compares%psf_cmp_ctls(i))
      end do
!
      end subroutine alloc_psf_compares_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine dup_psf_compare_ctls(ist_org, ist_new, nitem,          &
     &                                org_psf_comp_c, new_psf_comp_c)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(psf_compare_controls), intent(in) :: org_psf_comp_c
      type(psf_compare_controls), intent(inout) :: new_psf_comp_c
!
      integer(kind = kint) :: i
!
!
      do i = 1, nitem
        call copy_ctl_data_psf_compare                                  &
     &    (org_psf_comp_c%psf_cmp_ctls(i + ist_org),                    &
     &     new_psf_comp_c%psf_cmp_ctls(i + ist_new))
        new_psf_comp_c%psf_file_ctls(i + ist_new)                       &
     &                  = org_psf_comp_c%psf_file_ctls(i + ist_org)
      end do
!
      end subroutine dup_psf_compare_ctls
!
!  ---------------------------------------------------------------------
!
      end module t_ctl_data_psf_compares
