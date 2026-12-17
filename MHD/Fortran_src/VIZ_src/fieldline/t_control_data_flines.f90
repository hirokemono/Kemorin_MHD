!>@file   t_control_data_flines.f90
!!@brief  module t_control_data_flines
!!
!!@date  Programmed by H.Matsui in May, 2006
!
!>@brief control data for cross sections
!!
!!@verbatim
!!      subroutine dealloc_fline_ctl_struct(fline_ctls)
!!      subroutine alloc_fline_ctl_struct(num, fline_ctls)
!!      subroutine init_fline_ctl_struct(hd_block, fline_ctls)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(fieldline_controls), intent(inout) :: fline_ctls
!!
!!      subroutine dup_fline_controls_list(ist_org, ist_new, nitem,     &
!!     &                                   org_flines_c, new_flines_c)
!!        integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
!!        type(fieldline_controls), intent(in) ::    org_flines_c
!!        type(fieldline_controls), intent(inout) :: new_flines_c
!!
!!      subroutine add_fields_4_flines_to_fld_ctl(fline_ctls, field_ctl)
!!        type(fieldline_controls), intent(in) :: fline_ctls
!!        type(ctl_array_c3), intent(inout) :: field_ctl
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!    array  fieldline  1
!!      file  fieldline  'ctl_fline_magne'
!!    end array fieldline
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module t_control_data_flines
!
      use m_precision
      use m_constants
!
      use m_machine_parameter
      use t_ctl_data_field_line
!
      implicit  none
!
      type fieldline_controls
!>        Control block name
        character(len = kchara) :: block_name = 'fieldline'
!
!>        Number of fieldline controls
        integer(kind = kint) :: num_fline_ctl = 0
!>        External file name for fieldlines
        character(len = kchara), allocatable :: fname_fline_ctl(:)
!>        Structure of fieldline controls
        type(fline_ctl), allocatable :: fline_ctl_struct(:)
      end type fieldline_controls
!
!   --------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_fline_ctl_struct(fline_ctls)
!
      type(fieldline_controls), intent(inout) :: fline_ctls
!
      integer(kind = kint) :: i
!
      if(allocated(fline_ctls%fline_ctl_struct) .eqv. .FALSE.) return
!
      do i = 1, fline_ctls%num_fline_ctl
        call deallocate_cont_dat_fline(fline_ctls%fline_ctl_struct(i))
      end do
      deallocate(fline_ctls%fline_ctl_struct)
      deallocate(fline_ctls%fname_fline_ctl)
      fline_ctls%num_fline_ctl = 0
!
      end subroutine dealloc_fline_ctl_struct
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_fline_ctl_struct(num, fline_ctls)
!
      integer(kind = kint), intent(in) :: num
      type(fieldline_controls), intent(inout) :: fline_ctls
!
      fline_ctls%num_fline_ctl = num
      allocate(fline_ctls%fline_ctl_struct(fline_ctls%num_fline_ctl))
      allocate(fline_ctls%fname_fline_ctl(fline_ctls%num_fline_ctl))
!
      end subroutine alloc_fline_ctl_struct
!
!  ---------------------------------------------------------------------
!
      subroutine init_fline_ctl_struct(hd_block, fline_ctls)
!
      character(len=kchara), intent(in) :: hd_block
      type(fieldline_controls), intent(inout) :: fline_ctls
!
      fline_ctls%block_name = hd_block
      fline_ctls%num_fline_ctl = 0
!
      end subroutine init_fline_ctl_struct
!
!  ---------------------------------------------------------------------
!
      subroutine dup_fline_controls_list(ist_org, ist_new, nitem,       &
     &                                   org_flines_c, new_flines_c)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(fieldline_controls), intent(in) ::    org_flines_c
      type(fieldline_controls), intent(inout) :: new_flines_c
!
      integer(kind = kint) :: i, i_org, i_new
!
      do i = 1, nitem
        i_org = ist_org+i
        i_new = ist_new+i
        call dup_control_4_fline(org_flines_c%fline_ctl_struct(i_org),  &
                                 new_flines_c%fline_ctl_struct(i_new))
        new_flines_c%fname_fline_ctl(i_new)                             &
     &                          = org_flines_c%fname_fline_ctl(i_org)
      end do
!
      end subroutine dup_fline_controls_list
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine add_fields_4_flines_to_fld_ctl(fline_ctls, field_ctl)
!
      use t_control_array_character3
!
      type(fieldline_controls), intent(in) :: fline_ctls
      type(ctl_array_c3), intent(inout) :: field_ctl
!
      integer(kind = kint) :: i_fline
!
!
      do i_fline = 1, fline_ctls%num_fline_ctl
        call add_field_4_fline_to_fld_ctl                               &
     &     (fline_ctls%fline_ctl_struct(i_fline), field_ctl)
      end do
!
      end subroutine add_fields_4_flines_to_fld_ctl
!
!  ---------------------------------------------------------------------
!
      end module t_control_data_flines
