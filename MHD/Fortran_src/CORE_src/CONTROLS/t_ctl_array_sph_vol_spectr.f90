!>@file   t_ctl_array_sph_vol_spectr.f90
!!        module t_ctl_array_sph_vol_spectr
!!
!! @author H. Matsui
!! @date   Programmed in 2012
!!
!!
!>@brief control date for data ouput on circles
!!
!!@verbatim
!!      subroutine alloc_vol_spectr_controls(num, vol_spec_ctls)
!!        integer(kind = kint), intent(in) :: num
!!        type(vol_spectr_controls), intent(inout) :: vol_spec_ctls
!!      subroutine dealloc_vol_spectr_controls(vol_spec_ctls)
!!        type(vol_spectr_controls), intent(inout) :: vol_spec_ctls
!!
!!      subroutine init_vol_sprctr_ctls_labels(hd_block, vol_spec_ctls)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(vol_spectr_controls), intent(inout) :: vol_spec_ctls
!!      subroutine dup_vol_sprctr_ctls_list(ist_org, ist_new, nitem,    &
!!     &                                    org_v_specs, new_v_specs)
!!        integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
!!        type(vol_spectr_controls), intent(in) ::    org_v_specs
!!        type(vol_spectr_controls), intent(inout) :: new_v_specs
!! -----------------------------------------------------------------
!!
!!      control block for pickup spherical harmonics
!!
!!    array volume_spectrum_ctl
!!      begin volume_spectrum_ctl
!!        volume_average_prefix        'sph_ave_convective'
!!        volume_pwr_spectr_prefix     'sph_pwr_convective'
!!        volume_work_spectr_prefix    'sph_work_convective'
!!        volume_pwr_spectr_format     'ASCII'
!!        inner_radius_ctl           0.55
!!        outer_radius_ctl           1.4
!!      end volume_spectrum_ctl
!!
!!      begin volume_spectrum_ctl
!!        volume_average_prefix        'sph_ave_inner_core'
!!        volume_pwr_spectr_prefix     'sph_pwr_inner_core'
!!        volume_work_spectr_prefix    'sph_work_inner_core'
!!        volume_pwr_spectr_format     'gzip'
!!
!!        degree_spectra_switch         'On'
!!        order_spectra_switch          'On'
!!        diff_lm_spectra_switch        'On'
!!        axisymmetric_power_switch     'On'
!!
!!        inner_radius_ctl           0.0
!!        outer_radius_ctl           0.538
!!      end volume_spectrum_ctl
!!    end array volume_spectrum_ctl
!!
!! -----------------------------------------------------------------
!!@endverbatim
!
      module t_ctl_array_sph_vol_spectr
!
      use m_precision
!
      use t_read_control_elements
      use t_ctl_data_sph_vol_spectr
      use skip_comment_f
!
      implicit  none
!
!
!>      starucuture of volume spectr control array
      type vol_spectr_controls
!>        Control block name
        character(len = kchara) :: block_name = 'volume_spectrum_ctl'
!>        # of Structure for parameters at mid-depth in equator
        integer(kind = kint) :: num_vspec_ctl = 0
!>        file name for parameters at mid-depth in equator
        character(len = kchara), allocatable :: fname_vspec_ctl(:)
!>        Structure for parameters at mid-depth in equator
        type(volume_spectr_control), allocatable :: v_pwr(:)
      end type vol_spectr_controls
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine alloc_vol_spectr_controls(num, vol_spec_ctls)
!
      integer(kind = kint), intent(in) :: num
      type(vol_spectr_controls), intent(inout) :: vol_spec_ctls
!
      vol_spec_ctls%num_vspec_ctl = num
      allocate(vol_spec_ctls%v_pwr(num))
      allocate(vol_spec_ctls%fname_vspec_ctl(num))
!
      end subroutine alloc_vol_spectr_controls
!
!  ---------------------------------------------------------------------
!
      subroutine dealloc_vol_spectr_controls(vol_spec_ctls)
!
      type(vol_spectr_controls), intent(inout) :: vol_spec_ctls
!
      integer(kind = kint) :: i
!
      if(allocated(vol_spec_ctls%v_pwr) .eqv. .FALSE.) return
!
      do i = 1, vol_spec_ctls%num_vspec_ctl
        call reset_volume_spectr_control(vol_spec_ctls%v_pwr(i))
      end do
      deallocate(vol_spec_ctls%v_pwr, vol_spec_ctls%fname_vspec_ctl)
      vol_spec_ctls%num_vspec_ctl = 0
!
      end subroutine dealloc_vol_spectr_controls
!
!  ---------------------------------------------------------------------
!
      subroutine init_vol_sprctr_ctls_labels(hd_block, vol_spec_ctls)
!
      character(len=kchara), intent(in) :: hd_block
      type(vol_spectr_controls), intent(inout) :: vol_spec_ctls
!
      vol_spec_ctls%num_vspec_ctl = 0
      vol_spec_ctls%block_name = hd_block
!
      end subroutine init_vol_sprctr_ctls_labels
!
!  ---------------------------------------------------------------------
!
      subroutine dup_vol_sprctr_ctls_list(ist_org, ist_new, nitem,      &
     &                                    org_v_specs, new_v_specs)
!
      integer(kind = kint), intent(in) :: ist_org, ist_new, nitem
      type(vol_spectr_controls), intent(in) ::    org_v_specs
      type(vol_spectr_controls), intent(inout) :: new_v_specs
!
      integer(kind = kint) :: i
!
      do i = 1, nitem
        call copy_volume_spectr_control(org_v_specs%v_pwr(ist_org+i),   &
                                        new_v_specs%v_pwr(ist_new+i))
        new_v_specs%fname_vspec_ctl(ist_new+i)                          &
     &                   = org_v_specs%fname_vspec_ctl(ist_org+i)
      end do
!
      end subroutine dup_vol_sprctr_ctls_list
!
!  ---------------------------------------------------------------------
!
      end module t_ctl_array_sph_vol_spectr
