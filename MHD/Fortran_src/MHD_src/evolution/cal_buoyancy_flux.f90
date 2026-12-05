!> @file  cal_buoyancy_flux.f90
!!      module cal_buoyancy_flux
!!
!! @author  H. Matsui
!! @date Programmed in June, 2005
!
!> @brief Evaluate buoyancy flux
!!
!!@verbatim
!!      subroutine sel_buoyancy_flux(node, fl_prop, coef,               &
!!     &                             i_velo, i_scalar, i_flux, nod_fld)
!!        type(node_data), intent(in) :: node
!!        type(fluid_property), intent(in) :: fl_prop
!!        integer (kind = kint), intent(in) :: i_scalar, i_flux, i_velo
!!        real (kind = kreal), intent(in) :: coef
!!        type(phys_data), intent(inout) :: nod_fld
!!@endverbatim
!
      module cal_buoyancy_flux
!
      use m_precision
      use m_machine_parameter
!
      implicit none
!
      private :: cal_gravity_flux_radial, cal_gravity_flux_const
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine sel_buoyancy_flux(node, fl_prop, coef,                 &
     &                             i_velo, i_scalar, i_flux, nod_fld)
!
      use t_geometry_data
      use t_phys_data
      use t_physical_property
!
      type(node_data), intent(in) :: node
      type(fluid_property), intent(in) :: fl_prop
      integer (kind = kint), intent(in) :: i_scalar, i_flux, i_velo
      real (kind = kreal), intent(in) :: coef
!
      type(phys_data), intent(inout) :: nod_fld
!
!
      if(fl_prop%i_order_radial_g .eq. iflag_const_g) then
        call cal_gravity_flux_const                                     &
     &     (node%numnod, node%istack_nod_smp, fl_prop%grav, coef,       &
     &      nod_fld%ntot_phys, i_scalar, i_velo, i_flux, nod_fld%d_fld)
      else
        call cal_gravity_flux_radial(fl_prop%i_order_radial_g,          &
     &      node%numnod, node%istack_nod_smp, node%xx, node%rr,         &
     &      coef, nod_fld%ntot_phys, i_scalar, i_velo, i_flux,          &
     &      nod_fld%d_fld)
      end if
!
      end subroutine sel_buoyancy_flux
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine cal_gravity_flux_radial                                &
     &         (i_order, numnod, inod_smp_stack, xx, radius,            &
     &          coef_buo, ncomp_nod, i_scalar, i_velo, i_flux, d_nod)
!
      integer(kind = kint), intent(in) :: i_order
      integer(kind = kint), intent(in) :: numnod, ncomp_nod
      integer(kind = kint), intent(in) :: inod_smp_stack(0:np_smp)
      real(kind = kreal), intent(in) :: xx(numnod,3)
      real(kind = kreal), intent(in) :: radius(numnod)
      real(kind = kreal), intent(in) :: coef_buo
!
      integer(kind = kint), intent(in) :: i_scalar, i_velo, i_flux
      real(kind = kreal), intent(inout) :: d_nod(numnod,ncomp_nod)
!
      integer(kind = kint) :: ist, ied
!
!
      ist = inod_smp_stack(0) + 1
      ied = inod_smp_stack(np_smp)
!$omp parallel workshare
      d_nod(ist:ied,i_flux) = coef_buo * d_nod(ist:ied,i_scalar)        &
     &                     * (d_nod(ist:ied,i_velo  ) * xx(ist:ied,1)   &
     &                      + d_nod(ist:ied,i_velo+1) * xx(ist:ied,2)   &
     &                      + d_nod(ist:ied,i_velo+2) * xx(ist:ied,3))  &
     &                     * radius(ist:ied)**(i_order-1)
!$omp end parallel workshare
!
!
      end subroutine cal_gravity_flux_radial
!
! -----------------------------------------------------------------------
!
      subroutine cal_gravity_flux_const(numnod, inod_smp_stack, grav,   &
     &          coef_buo, ncomp_nod, i_scalar, i_velo, i_flux, d_nod)
!
      integer(kind = kint), intent(in) :: numnod, ncomp_nod
      integer(kind = kint), intent(in) :: inod_smp_stack(0:np_smp)
      real(kind = kreal), intent(in) :: coef_buo
      real(kind = kreal), intent(in) :: grav(3)
!
      integer(kind = kint), intent(in) :: i_scalar, i_velo, i_flux
      real(kind = kreal), intent(inout) :: d_nod(numnod,ncomp_nod)
!
      integer(kind = kint) :: ist, ied
!
!
      ist = inod_smp_stack(0) + 1
      ied = inod_smp_stack(np_smp)
!$omp parallel workshare
      d_nod(ist:ied,i_flux) = coef_buo * d_nod(ist:ied,i_scalar)        &
     &                       * (d_nod(ist:ied,i_velo  ) * grav(1)       &
     &                        + d_nod(ist:ied,i_velo+1) * grav(2)       &
     &                        + d_nod(ist:ied,i_velo+2) * grav(3))
!$omp end parallel workshare
!
      end subroutine cal_gravity_flux_const
!
! -----------------------------------------------------------------------
!
      end module cal_buoyancy_flux
