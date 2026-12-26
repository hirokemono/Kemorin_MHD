!>@file   t_ctl_array_SGS_filter.f90
!!@brief  module t_ctl_array_SGS_filter
!!
!!@date  Programmed by H.Matsui in May, 2006
!
!>@brief control data for isosurfaces
!!
!!@verbatim
!!      subroutine alloc_sgs_filter_ctl_stract(num, sph_fil_ctls)
!!      subroutine dealloc_sgs_filter_ctl_stract(sph_fil_ctls)
!!      subroutine init_sgs_filter_ctl_stract(hd_block, sph_fil_ctls)
!!        integer(kind = kint), intent(in) :: num
!!        character(len=kchara), intent(in) :: hd_block
!!        type(sph_filter_controls), intent(inout) :: sph_fil_ctls
!!      subroutine dup_sgs_filter_ctl_stract(ist_org, ist_new, nitem,   &
!!     &                                     org_iso_ctls, new_iso_ctls)
!!        integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
!!        type(sph_filter_controls), intent(in) ::    org_iso_ctls
!!        type(sph_filter_controls), intent(inout) :: new_iso_ctls
!!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!      array sph_filter_ctl
!!        begin sph_filter_ctl
!!          sph_filter_type      'gaussian'
!!!          sph_filter_type      'cutoff'
!!          radial_filter_type   'gaussian'
!!          number_of_moments
!!          radial_filter_width     1.0
!!          sphere_filter_width     1.0
!!        end   sph_filter_ctl
!!        begin sph_filter_ctl
!!          sph_filter_type      'recursive'
!!          radial_filter_type   'recursive'
!!          number_of_moments
!!          radial_filter_width     2.0
!!          sphere_filter_width     2.0
!!          sphere_filter_width     2.0
!!          first_reference_filter_ID    1
!!          second_reference_filter_ID   1
!!        end   sph_filter_ctl
!!      end array sph_filter_ctl
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module t_ctl_array_SGS_filter
!
      use m_precision
!
      use m_machine_parameter
      use t_ctl_data_SGS_filter
!
      implicit  none
!
!
      type sph_filter_controls
!>        Control block name
        character(len = kchara) :: block_name = 'isosurface_ctl'
!
!>        Number of array of spherical shell model filter
        integer(kind = kint) :: num_sph_filter_ctl
!>        file name for isosurface control
        character(len = kchara), allocatable :: fname_sfil_ctl(:)
!>        array of spherical shell model filter
        type(sph_filter_ctl_type), allocatable :: sph_filter_ctl(:)
      end type sph_filter_controls
!
!   --------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine alloc_sgs_filter_ctl_stract(num, sph_fil_ctls)
!
      integer(kind = kint), intent(in) :: num
      type(sph_filter_controls), intent(inout) :: sph_fil_ctls
!
      sph_fil_ctls%num_sph_filter_ctl = num
      allocate(sph_fil_ctls%sph_filter_ctl(num))
      allocate(sph_fil_ctls%fname_sfil_ctl(num))
!
      end subroutine alloc_sgs_filter_ctl_stract
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_sgs_filter_ctl_stract(sph_fil_ctls)
!
      type(sph_filter_controls), intent(inout) :: sph_fil_ctls
!
      integer(kind = kint) :: i
!
      if(allocated(sph_fil_ctls%sph_filter_ctl) .eqv. .FALSE.) return
!
      do i = 1, sph_fil_ctls%num_sph_filter_ctl
        call reset_control_4_SGS_filter(sph_fil_ctls%sph_filter_ctl(i))
      end do
      deallocate(sph_fil_ctls%sph_filter_ctl)
      deallocate(sph_fil_ctls%fname_sfil_ctl)
!
      sph_fil_ctls%num_sph_filter_ctl = 0
!
      end subroutine dealloc_sgs_filter_ctl_stract
!
!  ---------------------------------------------------------------------
!
      subroutine init_sgs_filter_ctl_stract(hd_block, sph_fil_ctls)
!
      character(len=kchara), intent(in) :: hd_block
      type(sph_filter_controls), intent(inout) :: sph_fil_ctls
!
      sph_fil_ctls%num_sph_filter_ctl = 0
      sph_fil_ctls%block_name = hd_block
!
      end subroutine init_sgs_filter_ctl_stract
!
!  ---------------------------------------------------------------------
!
      subroutine dup_sgs_filter_ctl_stract(ist_org, ist_new, nitem,     &
     &                                     org_sfil_c, new_sfil_c)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(sph_filter_controls), intent(in) ::    org_sfil_c
      type(sph_filter_controls), intent(inout) :: new_sfil_c
!
      integer(kind = kint) :: i, iorg, inew
!
      do i = 1, nitem
        iorg = ist_org + i
        inew = ist_new + i
        call copy_control_4_SGS_filter(org_sfil_c%sph_filter_ctl(iorg), &
                               new_sfil_c%sph_filter_ctl(inew))
        new_sfil_c%fname_sfil_ctl(inew)                                 &
     &                        = org_sfil_c%fname_sfil_ctl(iorg)
      end do
!
      end subroutine dup_sgs_filter_ctl_stract
!
!  ---------------------------------------------------------------------
!
      end module t_ctl_array_SGS_filter
