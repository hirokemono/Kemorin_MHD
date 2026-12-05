!> @file  cal_sgs_buoyancy_flux.f90
!!      module cal_sgs_buoyancy_flux
!!
!! @author  H. Matsui
!! @date Programmed in June, 2005
!
!> @brief Evaluate SGS buoyancy flux
!!
!!@verbatim
!!      subroutine cal_SGS_gravity_flux(node, fl_prop, coef,            &
!!     &                                i_sgs, i_flux, nod_fld)
!!        type(node_data), intent(in) :: node
!!        type(fluid_property), intent(in) :: fl_prop
!!        integer (kind = kint), intent(in) :: i_sgs, i_flux
!!        real (kind = kreal), intent(in) :: coef
!!        type(phys_data), intent(inout) :: nod_fld
!!@endverbatim
!
      module cal_sgs_buoyancy_flux
!
      use m_precision
!
      use m_machine_parameter
!
      implicit none
!
      private :: cal_SGS_gravity_flux_radial
      private :: cal_SGS_gravity_flux_const
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine cal_SGS_gravity_flux(node, fl_prop, coef,              &
     &                                i_sgs, i_flux, nod_fld)
!
      use t_geometry_data
      use t_phys_data
      use t_physical_property
!
      type(node_data), intent(in) :: node
      type(fluid_property), intent(in) :: fl_prop
      integer (kind = kint), intent(in) :: i_sgs, i_flux
      real (kind = kreal), intent(in) :: coef
!
      type(phys_data), intent(inout) :: nod_fld
!
!
      if(fl_prop%i_order_radial_g .eq. iflag_const_g) then
        call cal_SGS_gravity_flux_const                                 &
     &     (node%numnod, node%istack_nod_smp, fl_prop%grav,             &
     &      coef, nod_fld%ntot_phys, i_sgs, i_flux, nod_fld%d_fld)
      else
        call cal_SGS_gravity_flux_radial(fl_prop%i_order_radial_g,      &
     &      node%numnod, node%istack_nod_smp, node%xx, node%rr,         &
     &      coef, nod_fld%ntot_phys, i_sgs, i_flux, nod_fld%d_fld)
      end if
!
      end subroutine cal_SGS_gravity_flux
!
! -----------------------------------------------------------------------
! -----------------------------------------------------------------------
!
      subroutine cal_SGS_gravity_flux_radial(i_order_radial_g,         &
     &          numnod, inod_smp_stack, xx, radius, coef_buo,          &
     &          ncomp_nod, i_sgs, i_flux, d_nod)
!
      integer(kind = kint), intent(in) :: i_order_radial_g
      integer(kind = kint), intent(in) :: numnod, ncomp_nod
      integer(kind = kint), intent(in) :: inod_smp_stack(0:np_smp)
      real(kind = kreal), intent(in) :: xx(numnod,3)
      real(kind = kreal), intent(in) :: radius(numnod)
!
      integer (kind = kint), intent(in) :: i_sgs, i_flux
      real (kind = kreal), intent(in) :: coef_buo
!
      real (kind = kreal), intent(inout) :: d_nod(numnod,ncomp_nod)
!
      integer(kind = kint) :: ist, ied
!
!
      ist = inod_smp_stack(0) + 1
      ied = inod_smp_stack(np_smp)
!$omp parallel workshare
      d_nod(ist:ied,i_flux) = (d_nod(ist:ied,i_sgs  ) * xx(ist:ied,1)   &
     &                       + d_nod(ist:ied,i_sgs+1) * xx(ist:ied,2)   &
     &                       + d_nod(ist:ied,i_sgs+2) * xx(ist:ied,3))  &
     &                     * radius(ist:ied)**(i_order_radial_g-1)      &
     &                     * coef_buo
!$omp end parallel workshare
!
!
      end subroutine cal_SGS_gravity_flux_radial
!
! -----------------------------------------------------------------------
!
      subroutine cal_SGS_gravity_flux_const(numnod, inod_smp_stack,     &
     &          grav, coef_buo, ncomp_nod, i_sgs, i_flux, d_nod)
!
      integer(kind = kint), intent(in) :: numnod, ncomp_nod
      integer(kind = kint), intent(in) :: inod_smp_stack(0:np_smp)
      integer (kind = kint), intent(in) :: i_sgs, i_flux
      real (kind = kreal), intent(in) :: coef_buo
      real (kind = kreal), intent(in) :: grav(3)
!
      real (kind = kreal), intent(inout) :: d_nod(numnod,ncomp_nod)
!
      integer(kind = kint) :: ist, ied
!
!
      ist = inod_smp_stack(0) + 1
      ied = inod_smp_stack(np_smp)
!$omp parallel workshare
      d_nod(ist:ied,i_flux) = (d_nod(ist:ied,i_sgs  ) * grav(1)         &
     &                       + d_nod(ist:ied,i_sgs+1) * grav(2)         &
     &                       + d_nod(ist:ied,i_sgs+2) * grav(3))        &
     &                     * coef_buo
!$omp end parallel workshare
!
      end subroutine cal_SGS_gravity_flux_const
!
! -----------------------------------------------------------------------
!
      end module cal_sgs_buoyancy_flux
