!>@file   t_control_data_maskings.f90
!!@brief  module t_control_data_maskings
!!
!!@author H. Matsui
!!@date Programmed in 2006
!
!> @brief control data for parallel volume rendering
!!
!!@verbatim
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      subroutine alloc_mul_masking_ctl(num, mul_mask_c)
!!      subroutine dealloc_mul_masking_ctl(mul_mask_c)
!!         integer(kind = kint), intent(in) :: num
!!         type(multi_masking_ctl), intent(inout) :: mul_mask_c
!!
!!      subroutine dup_mul_masking_ctl(ist_org, ist_new, nitem,         &
!!     &                               org_mul_mask_c, new_mul_mask_c)
!!      subroutine dup_all_masking_controls(org_mul_mask_c,             &
!!     &                                    new_mul_mask_c)
!!        integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
!!        type(multi_masking_ctl), intent(in) :: org_mul_mask_c
!!        type(multi_masking_ctl), intent(inout) :: new_mul_mask_c
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      array masking_control
!!        begin masking_control
!!          masking_field        magnetic_field
!!          masking_component    amplitude
!!          array masking_range      1
!!            masking_range       0.5    0.8
!!            ...
!!          end array masking_range
!!        end masking_control
!!        ...
!!      end array masking_control
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module t_control_data_maskings
!
      use m_precision
!
      use m_machine_parameter
      use t_read_control_elements
      use t_control_data_masking
      use skip_comment_f
!
      implicit  none
!
!
      type multi_masking_ctl
!>        Control block name
        character(len = kchara) :: block_name = 'masking_control'
!>        Number of structure for maksing control
        integer(kind = kint) :: num_masking_ctl = 0
!>        External file name for masking
        character(len = kchara), allocatable :: fname_mask_ctl(:)
!>        Structure for maksing control
        type(masking_by_field_ctl), allocatable :: mask_ctl(:)
      end type multi_masking_ctl
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_mul_masking_ctl(mul_mask_c)
!
      type(multi_masking_ctl), intent(inout) :: mul_mask_c
!
      integer(kind = kint) :: i
!
      if(allocated(mul_mask_c%mask_ctl)) then
        do i = 1, mul_mask_c%num_masking_ctl
          call dealloc_masking_ctl_flags(mul_mask_c%mask_ctl(i))
        end do
!
        deallocate(mul_mask_c%mask_ctl)
        deallocate(mul_mask_c%fname_mask_ctl)
      end if
      mul_mask_c%num_masking_ctl = 0
!
      end subroutine dealloc_mul_masking_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_mul_masking_ctl(num, mul_mask_c)
!
      integer(kind = kint), intent(in) :: num
      type(multi_masking_ctl), intent(inout) :: mul_mask_c
!
!
      mul_mask_c%num_masking_ctl = num
      allocate(mul_mask_c%fname_mask_ctl(mul_mask_c%num_masking_ctl))
      allocate(mul_mask_c%mask_ctl(mul_mask_c%num_masking_ctl))
!
      end subroutine alloc_mul_masking_ctl
!
! -----------------------------------------------------------------------
!
      subroutine dup_mul_masking_ctl(ist_org, ist_new, nitem,           &
     &                               org_mul_mask_c, new_mul_mask_c)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(multi_masking_ctl), intent(in) :: org_mul_mask_c
      type(multi_masking_ctl), intent(inout) :: new_mul_mask_c
!
      integer(kind = kint) :: i
!
!
      do i = 1, nitem
        call dup_masking_ctl_data(org_mul_mask_c%mask_ctl(i+ist_org),   &
     &                            new_mul_mask_c%mask_ctl(i+ist_new))
        new_mul_mask_c%fname_mask_ctl(i+ist_new)                        &
     &                       = org_mul_mask_c%fname_mask_ctl(i+ist_org)
      end do
!
      end subroutine dup_mul_masking_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine dup_all_masking_controls(org_mul_mask_c,               &
     &                                    new_mul_mask_c)
!
      type(multi_masking_ctl), intent(in) :: org_mul_mask_c
      type(multi_masking_ctl), intent(inout) :: new_mul_mask_c
!
!
      new_mul_mask_c%block_name = org_mul_mask_c%block_name
      call alloc_mul_masking_ctl(org_mul_mask_c%num_masking_ctl,        &
     &                           new_mul_mask_c)
      call dup_mul_masking_ctl(izero, izero,                            &
     &                         org_mul_mask_c%num_masking_ctl,          &
     &                         org_mul_mask_c, new_mul_mask_c)
!
      end subroutine dup_all_masking_controls
!
!  ---------------------------------------------------------------------
!
      end module t_control_data_maskings
