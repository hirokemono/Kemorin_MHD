!>@file   t_control_data_maps.f90
!!@brief  module t_control_data_maps
!!
!!@date  Programmed by H.Matsui in May, 2006
!
!>@brief control data for cross sections
!!
!!@verbatim
!!      subroutine alloc_map_ctl_stract(num, map_ctls)
!!      subroutine dealloc_map_ctl_stract(map_ctls)
!!      subroutine init_map_ctls_labels(hd_block, map_ctls)
!!        integer(kind = kint), intent(in) :: num
!!        character(len=kchara), intent(in) :: hd_block
!!        type(map_rendering_controls), intent(inout) :: map_ctls
!!      subroutine dup_map_ctls_list(ist_org, ist_new, nitem,           &
!!     &                             org_map_ctls, new_map_ctls)
!!        integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
!!        type(map_rendering_controls), intent(in) ::    org_map_ctls
!!        type(map_rendering_controls), intent(inout) :: new_map_ctls
!!
!!      subroutine add_fields_4_maps_to_fld_ctl(map_ctls, field_ctl)
!!        type(map_rendering_controls), intent(in) :: map_ctls
!!        type(ctl_array_c3), intent(inout) :: field_ctl
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!    array map_rendering_ctl
!!      file   map_rendering_ctl   'ctl_map_cmb'
!!    end array map_rendering_ctl
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module t_control_data_maps
!
      use m_precision
!
      use m_machine_parameter
      use t_control_data_4_map
!
      implicit  none
!
!
      type map_rendering_controls
!>        Control block name
        character(len = kchara) :: block_name = 'map_rendering_ctl'
!>        # of structure of sections control
        integer(kind = kint) :: num_map_ctl = 0
!>        External section control file names
        character(len = kchara), allocatable :: fname_map_ctl(:)
!>        Structure of sections control
        type(map_ctl), allocatable :: map_ctl_struct(:)
      end type map_rendering_controls
!
!   --------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_map_ctl_stract(num, map_ctls)
!
      use ctl_data_map_rendering_IO
!
      integer(kind = kint), intent(in) :: num
      type(map_rendering_controls), intent(inout) :: map_ctls
!
!
      map_ctls%num_map_ctl = num
      allocate(map_ctls%map_ctl_struct(map_ctls%num_map_ctl))
      allocate(map_ctls%fname_map_ctl(map_ctls%num_map_ctl))
!
      end subroutine alloc_map_ctl_stract
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_map_ctl_stract(map_ctls)
!
      type(map_rendering_controls), intent(inout) :: map_ctls
!
      integer(kind = kint) :: i
!
      if(allocated(map_ctls%map_ctl_struct) .eqv. .FALSE.) return
!
      do i = 1, map_ctls%num_map_ctl
        call dealloc_cont_dat_4_map(map_ctls%map_ctl_struct(i))
      end do
!
      deallocate(map_ctls%map_ctl_struct, map_ctls%fname_map_ctl)
      map_ctls%num_map_ctl = 0
!
      end subroutine dealloc_map_ctl_stract
!
!  ---------------------------------------------------------------------
!
      subroutine init_map_ctls_labels(hd_block, map_ctls)
!
      character(len=kchara), intent(in) :: hd_block
      type(map_rendering_controls), intent(inout) :: map_ctls
!
      map_ctls%num_map_ctl = 0
      map_ctls%block_name = hd_block
!
      end subroutine init_map_ctls_labels
!
!  ---------------------------------------------------------------------
!
      subroutine dup_map_ctls_list(ist_org, ist_new, nitem,             &
     &                             org_map_ctls, new_map_ctls)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(map_rendering_controls), intent(in) ::    org_map_ctls
      type(map_rendering_controls), intent(inout) :: new_map_ctls
!
      integer(kind = kint) :: i
!
      do i = 1, nitem
        call dup_control_4_map(org_map_ctls%map_ctl_struct(ist_org+i),  &
                               new_map_ctls%map_ctl_struct(ist_new+i))
        new_map_ctls%fname_map_ctl(ist_new+i)                           &
     &                        = org_map_ctls%fname_map_ctl(ist_org+i)
      end do
!
      end subroutine dup_map_ctls_list
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine add_fields_4_maps_to_fld_ctl(map_ctls, field_ctl)
!
      use t_control_array_character3
!
      type(map_rendering_controls), intent(in) :: map_ctls
      type(ctl_array_c3), intent(inout) :: field_ctl
!
      integer(kind = kint) :: i_psf
!
!
      do i_psf = 1, map_ctls%num_map_ctl
        call add_fields_4_map_to_fld_ctl                                &
     &     (map_ctls%map_ctl_struct(i_psf), field_ctl)
      end do
!
      end subroutine add_fields_4_maps_to_fld_ctl
!
!  ---------------------------------------------------------------------
!
      end module t_control_data_maps
