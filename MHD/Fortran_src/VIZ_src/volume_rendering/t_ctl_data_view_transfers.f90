!>@file   t_ctl_data_view_transfers.f90
!!@brief  module t_ctl_data_view_transfers
!!
!!@author H. Matsui
!!@date Programmed in 2006
!
!>@brief Control inputs for multiple PVR view parameter
!!
!!@verbatim
!!      subroutine alloc_multi_modeview_ctl(num, mul_mats_c)
!!      subroutine dealloc_multi_modeview_ctl(mul_mats_c)
!!      subroutine init_multi_modeview_ctl(hd_block, mul_mats_c)
!!        integer(kind = kint), intent(in) :: num
!!        character(len=kchara), intent(in) :: hd_block
!!        type(multi_modelview_ctl), intent(inout) :: mul_mats_c
!!
!!      subroutine dup_view_trans_ctls_list(ist_org, ist_new, nitem,    &
!!     &                                    org_mul_mats_c,             &
!!     &                                    new_mul_mats_c)
!!        integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
!!        type(multi_modelview_ctl), intent(in) ::    org_mul_mats_c
!!        type(multi_modelview_ctl), intent(inout) :: new_mul_mats_c
!!
!!      subroutine dup_mul_view_trans_ctl(org_mul_mats_c,               &
!!     &                                  new_mul_mats_c)
!!        type(multi_modelview_ctl), intent(in) :: org_mul_mats_c
!!        type(multi_modelview_ctl), intent(inout) :: new_mul_mats_c
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!    array view_transform_ctl
!!      file  view_transform_ctl  control_view
!!
!!      begin view_transform_ctl
!!        ..
!!      end
!!    end array view_transform_ctl
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module t_ctl_data_view_transfers
!
      use m_precision
!
      use m_machine_parameter
      use t_read_control_elements
      use t_control_array_character
      use t_ctl_data_4_view_transfer
      use skip_comment_f
!
      implicit  none
!
!
!>        Structure of modelview parameters or file names to load
      type multi_modelview_ctl
!>        Control block name
        character(len = kchara) :: block_name = 'view_transform_ctl'
!
!>         Number of modelview parameter block
        integer(kind = kint) :: num_modelviews_c = 0
!>        File name for external control file
        character(len=kchara), allocatable :: fname_mat_ctl(:)
!>         Lists of view parameters
        type(modeview_ctl), allocatable :: matrices(:)
      end type multi_modelview_ctl
!
!  ---------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine dealloc_multi_modeview_ctl(mul_mats_c)
!
      type(multi_modelview_ctl), intent(inout) :: mul_mats_c
!
!
     if(allocated(mul_mats_c%matrices)) then
        call dealloc_mul_view_trans_ctl                                 &
     &     (mul_mats_c%num_modelviews_c, mul_mats_c%matrices)
        deallocate(mul_mats_c%matrices, mul_mats_c%fname_mat_ctl)
      end if
!
      mul_mats_c%num_modelviews_c = 0
!
      end subroutine dealloc_multi_modeview_ctl
!
! -----------------------------------------------------------------------
!
      subroutine alloc_multi_modeview_ctl(num, mul_mats_c)
!
      integer(kind = kint), intent(in) :: num
      type(multi_modelview_ctl), intent(inout) :: mul_mats_c
!
!
      mul_mats_c%num_modelviews_c = num
      allocate(mul_mats_c%matrices(mul_mats_c%num_modelviews_c))
      allocate(mul_mats_c%fname_mat_ctl(mul_mats_c%num_modelviews_c))
!
      end subroutine alloc_multi_modeview_ctl
!
! -----------------------------------------------------------------------
!
      subroutine init_multi_modeview_ctl(hd_block, mul_mats_c)
!
      character(len=kchara), intent(in) :: hd_block
      type(multi_modelview_ctl), intent(inout) :: mul_mats_c
!
!
      mul_mats_c%block_name =       hd_block
      mul_mats_c%num_modelviews_c = 0
!
      end subroutine init_multi_modeview_ctl
!
! -----------------------------------------------------------------------
!
      subroutine dup_view_trans_ctls_list(ist_org, ist_new, nitem,      &
     &                                    org_mul_mats_c,               &
     &                                    new_mul_mats_c)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(multi_modelview_ctl), intent(in) ::    org_mul_mats_c
      type(multi_modelview_ctl), intent(inout) :: new_mul_mats_c
!
      integer(kind = kint) :: i
!
      do i = 1, nitem
        call dup_view_transfer_ctl(org_mul_mats_c%matrices(ist_org+i),  &
                                   new_mul_mats_c%matrices(ist_new+i))
        new_mul_mats_c%fname_mat_ctl(ist_new+i)                         &
     &                        = org_mul_mats_c%fname_mat_ctl(ist_org+i)
      end do
!
      end subroutine dup_view_trans_ctls_list
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine dup_mul_view_trans_ctl(org_mul_mats_c,                 &
     &                                  new_mul_mats_c)
!
      type(multi_modelview_ctl), intent(in) :: org_mul_mats_c
      type(multi_modelview_ctl), intent(inout) :: new_mul_mats_c
!
      integer(kind = kint) :: i
!
      new_mul_mats_c%block_name = org_mul_mats_c%block_name
      call alloc_multi_modeview_ctl(org_mul_mats_c%num_modelviews_c,    &
     &                              new_mul_mats_c)
!
      do i = 1, new_mul_mats_c%num_modelviews_c
        call dup_view_transfer_ctl(org_mul_mats_c%matrices(i),          &
     &                             new_mul_mats_c%matrices(i))
        new_mul_mats_c%fname_mat_ctl(i)                                 &
     &     = org_mul_mats_c%fname_mat_ctl(i)
      end do
!
      end subroutine dup_mul_view_trans_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_mul_view_trans_ctl(num_mat, matrices)
!
      integer(kind = kint), intent(in) :: num_mat
      type(modeview_ctl), intent(inout) :: matrices(num_mat)
!
      integer(kind = kint) :: i
!
!
      do i = 1, num_mat
        call dealloc_view_transfer_ctl(matrices(i))
      end do
!
      end subroutine dealloc_mul_view_trans_ctl
!
!  ---------------------------------------------------------------------
!
      end module t_ctl_data_view_transfers
