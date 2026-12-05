!>@file   set_buoyancy_at_node.f90
!!        module set_buoyancy_at_node
!!
!! @author H. Matsui
!! @date   Programmed in July, 2010
!!
!> @brief Buoyancies at each node for FEM_MHD
!!
!!@verbatim
!!      subroutine set_gravity_2_each_node(coef,i_field, i_res,         &
!!     &                                   node, fl_prop, nod_fld)
!!        integer(kind = kint), intent(in) :: i_field, i_res
!!        real(kind = kreal), intent(in) :: coef
!!        type(node_data), intent(in) :: node
!!        type(fluid_property), intent(in) :: fl_prop
!!        type(phys_data), intent(inout) :: nod_fld
!!      subroutine set_boussinesq_density_2_node(numnod, inod_smp_stack,&
!!     &          c_t, c_d, ncomp_nod, i_t, i_d, i_rho, d_nod)
!!        integer(kind = kint), intent(in) :: numnod, ncomp_nod
!!        integer(kind = kint), intent(in) :: inod_smp_stack(0:np_smp)
!!        integer(kind = kint), intent(in) :: i_t, i_d, i_rho
!!        real(kind = kreal), intent(in) :: c_t, c_d
!!        real(kind = kreal), intent(inout) :: d_nod(numnod,ncomp_nod)
!!
!!      subroutine add_int_nodal_buoyancy(numnod, inod_smp_stack,       &
!!     &          ncomp_nod, i_fc, d_nod, ml, ff)
!!        integer(kind = kint), intent(in) :: numnod
!!        integer(kind = kint), intent(in) :: inod_smp_stack(0:np_smp)
!!        integer (kind=kint), intent(in) :: ncomp_nod, i_fc
!!        real(kind = kreal), intent(in) :: d_nod(numnod,ncomp_nod)
!!        real (kind=kreal), intent(in) :: ml(numnod)
!!        real (kind=kreal), intent(inout) :: ff(numnod,3)
!!@endverbatim
!
      module set_buoyancy_at_node
!
      use m_precision
      use m_machine_parameter
!
      implicit none
!
      private :: const_gravity_each_node, radial_gravity_each_node
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine set_gravity_2_each_node(coef,i_field, i_res,           &
     &                                   node, fl_prop, nod_fld)
!
      use t_geometry_data
      use t_phys_data
      use t_physical_property
!
      integer(kind = kint), intent(in) :: i_field, i_res
      real(kind = kreal), intent(in) :: coef
      type(node_data), intent(in) :: node
      type(fluid_property), intent(in) :: fl_prop
!
      type(phys_data), intent(inout) :: nod_fld
!
!
      if(fl_prop%i_order_radial_g .eq. iflag_const_g) then
        call const_gravity_each_node                                    &
     &     (node%numnod, node%istack_nod_smp, coef, fl_prop%grav,       &
     &      nod_fld%ntot_phys, i_field, i_res, nod_fld%d_fld)
      else
        call radial_gravity_each_node(fl_prop%i_order_radial_g,         &
     &      node%numnod, node%istack_nod_smp, node%xx, node%rr,         &
     &      coef, nod_fld%ntot_phys, i_field, i_res, nod_fld%d_fld)
      end if
!
      end subroutine set_gravity_2_each_node
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_boussinesq_density_2_node(numnod, inod_smp_stack,  &
     &          c_t, c_d, ncomp_nod, i_t, i_d, i_rho, d_nod)
!
      integer(kind = kint), intent(in) :: numnod, ncomp_nod
      integer(kind = kint), intent(in) :: inod_smp_stack(0:np_smp)
!
      integer(kind = kint), intent(in) :: i_t, i_d, i_rho
      real(kind = kreal), intent(in) :: c_t, c_d
!
      real(kind = kreal), intent(inout) :: d_nod(numnod,ncomp_nod)
!
      integer(kind = kint) :: ist, ied
      real(kind = kreal) :: cratio
!
!
       cratio = c_d/c_t
       ist = inod_smp_stack(0) + 1
       ied = inod_smp_stack(np_smp)
!$omp parallel workshare
      d_nod(ist:ied,i_rho  ) = -(d_nod(ist:ied,i_t)                     &
     &                        + cratio * d_nod(ist:ied,i_d) )
!$omp end parallel workshare
!
      end subroutine set_boussinesq_density_2_node
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine const_gravity_each_node(numnod, inod_smp_stack,        &
     &          coef, grav, ncomp_nod, i_field, i_res, d_nod)
!
      integer(kind = kint), intent(in) :: numnod, ncomp_nod
      integer(kind = kint), intent(in) :: inod_smp_stack(0:np_smp)
!
      integer(kind = kint), intent(in) :: i_field, i_res
      real(kind = kreal), intent(in) :: coef
      real(kind = kreal), intent(in) :: grav(3)
!
      real(kind = kreal), intent(inout) :: d_nod(numnod,ncomp_nod)
!
      integer(kind = kint) :: ist, ied
!
!
      ist = inod_smp_stack(0) + 1
      ied = inod_smp_stack(np_smp)
!$omp parallel workshare
      d_nod(ist:ied,i_res  ) = coef * grav(1) * d_nod(ist:ied,i_field)
      d_nod(ist:ied,i_res+1) = coef * grav(2) * d_nod(ist:ied,i_field)
      d_nod(ist:ied,i_res+2) = coef * grav(3) * d_nod(ist:ied,i_field)
!$omp end parallel workshare
!
      end subroutine const_gravity_each_node
!
!  ---------------------------------------------------------------------
!
      subroutine radial_gravity_each_node(i_order_radial_g,             &
     &          numnod, inod_smp_stack, xx, radius, coef,               &
     &          ncomp_nod, i_field, i_res, d_nod)
!
      integer(kind = kint), intent(in) :: i_order_radial_g
      integer(kind = kint), intent(in) :: numnod, ncomp_nod
      integer(kind = kint), intent(in) :: inod_smp_stack(0:np_smp)
      real(kind = kreal), intent(in) :: xx(numnod,3)
      real(kind = kreal), intent(in) :: radius(numnod)
!
      integer(kind = kint), intent(in) :: i_field, i_res
      real(kind = kreal), intent(in) :: coef
!
      real(kind = kreal), intent(inout) :: d_nod(numnod,ncomp_nod)
!
      integer(kind = kint) :: ist, ied
!
!
      ist = inod_smp_stack(0) + 1
      ied = inod_smp_stack(np_smp)
!$omp parallel workshare
      d_nod(ist:ied,i_res  ) = coef * xx(ist:ied,1)                     &
     &                        * d_nod(ist:ied,i_field)                  &
     &                        * radius(ist:ied)**(i_order_radial_g-1)
      d_nod(ist:ied,i_res+1) = coef * xx(ist:ied,2)                     &
     &                        * d_nod(ist:ied,i_field)                  &
     &                        * radius(ist:ied)**(i_order_radial_g-1)
      d_nod(ist:ied,i_res+2) = coef * xx(ist:ied,3)                     &
     &                        * d_nod(ist:ied,i_field)                  &
     &                        * radius(ist:ied)**(i_order_radial_g-1)
!$omp end parallel workshare
!
      end subroutine radial_gravity_each_node
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine add_int_nodal_buoyancy(numnod, inod_smp_stack,         &
     &          ncomp_nod, i_fc, d_nod, ml, ff)
!
      integer(kind = kint), intent(in) :: numnod
      integer(kind = kint), intent(in) :: inod_smp_stack(0:np_smp)
!
      integer (kind=kint), intent(in) :: ncomp_nod, i_fc
      real(kind = kreal), intent(in) :: d_nod(numnod,ncomp_nod)
      real (kind=kreal), intent(in) :: ml(numnod)
!
      real (kind=kreal), intent(inout) :: ff(numnod,3)
!
      integer (kind=kint) :: ist, ied
!
!
      ist = inod_smp_stack(0) + 1
      ied = inod_smp_stack(np_smp)
!$omp parallel workshare
      ff(ist:ied,1) = ff(ist:ied,1) + d_nod(ist:ied,i_fc  )*ml(ist:ied)
      ff(ist:ied,2) = ff(ist:ied,2) + d_nod(ist:ied,i_fc+1)*ml(ist:ied)
      ff(ist:ied,3) = ff(ist:ied,3) + d_nod(ist:ied,i_fc+2)*ml(ist:ied)
!$omp end parallel workshare
!
      end subroutine add_int_nodal_buoyancy
!
! ----------------------------------------------------------------------
!
      end module set_buoyancy_at_node
