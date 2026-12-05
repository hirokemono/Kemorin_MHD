!>@file   gravity_vec_each_ele.f90
!!@brief  module gravity_vec_each_ele
!!
!!@author H. Matsui
!!@date Programmed in July, 2005
!@n     Modified by H. Matsui on May, 2009
!
!>@brief Evaluate buoyancy at each element
!!
!!@verbatim
!!      subroutine set_gravity_vec_each_ele(node, ele, nod_fld, fl_prop,&
!!     &                                    k2, i_field, ak_buo, vect_e)
!!      subroutine set_double_gvec_each_ele(node, ele, nod_fld, fl_prop,&
!!     &          k2, i_src1, i_src2, ak_buo1, ak_buo2, vect_e)
!!        type(node_data), intent(in) :: node
!!        type(element_data), intent(in) :: ele
!!        type(phys_data),    intent(in) :: nod_fld
!!        type(fluid_property), intent(in) :: fl_prop
!!        integer(kind = kint), intent(in) :: k2, i_field
!!        integer(kind = kint), intent(in) :: i_src1, i_src2
!!        real(kind = kreal), intent(in) :: grav(3)
!!        real(kind = kreal), intent(in) :: ak_buo(ele%numele)
!!        real(kind = kreal), intent(in) :: ak_buo1(ele%numele)
!!        real(kind = kreal), intent(in) :: ak_buo2(ele%numele)
!!        real(kind = kreal), intent(inout) :: vect_e(ele%numele,3)
!!
!!      subroutine set_gravity_on_each_ele(node, ele, nod_fld, fl_prop, &
!!     &                                 k2, nd, i_field, ak_buo, buo_e)
!!      subroutine set_double_g_each_ele(node, ele, nod_fld, fl_prop,   &
!!     &          k2, nd, i_src1, i_src2, ak_buo1, ak_buo2, buo_e)
!!        type(node_data), intent(in) :: node
!!        type(element_data), intent(in) :: ele
!!        type(phys_data),    intent(in) :: nod_fld
!!        type(fluid_property), intent(in) :: fl_prop
!!        integer(kind = kint), intent(in) :: nd, k2, i_field
!!        integer(kind = kint), intent(in) :: i_src1, i_src2
!!        real(kind = kreal), intent(in) :: ak_buo(ele%numele)
!!        real(kind = kreal), intent(in) :: ak_buo1(ele%numele)
!!        real(kind = kreal), intent(in) :: ak_buo2(ele%numele)
!!        real(kind = kreal), intent(inout) :: buo_e(ele%numele)
!!@endverbatim
!
      module gravity_vec_each_ele
!
      use m_precision
      use m_machine_parameter
      use t_geometry_data
      use t_phys_data
      use t_physical_property
!
      implicit none
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine set_gravity_vec_each_ele(node, ele, nod_fld, fl_prop,  &
     &                                    k2, i_field, ak_buo, vect_e)
!
      use gravity_vec_on_each_element
!
      type(node_data), intent(in) :: node
      type(element_data), intent(in) :: ele
      type(phys_data),    intent(in) :: nod_fld
      type(fluid_property), intent(in) :: fl_prop
!
      integer(kind = kint), intent(in) :: k2, i_field
      real (kind=kreal), intent(in) :: ak_buo(ele%numele)
!
      real (kind=kreal), intent(inout) :: vect_e(ele%numele,3)
!
!
      if(fl_prop%i_order_radial_g .eq. iflag_const_g) then
        call const_gvec_each_element(node%numnod, ele%numele,           &
     &      ele%nnod_4_ele, ele%ie, np_smp, ele%istack_ele_smp,         &
     &      k2, i_field, nod_fld%ntot_phys, nod_fld%d_fld,              &
     &      fl_prop%grav, ak_buo, vect_e)
      else
        call radial_gvec_each_element(node%numnod, ele%numele,          &
     &      ele%nnod_4_ele, ele%ie, np_smp, ele%istack_ele_smp,         &
     &      node%xx, node%rr, k2, i_field, nod_fld%ntot_phys,           &
     &      nod_fld%d_fld, fl_prop%i_order_radial_g, ak_buo, vect_e)
      end if
!
      end subroutine set_gravity_vec_each_ele
!
!  ---------------------------------------------------------------------
!
      subroutine set_double_gvec_each_ele(node, ele, nod_fld, fl_prop,  &
     &          k2, i_src1, i_src2, ak_buo1, ak_buo2, vect_e)
!
      use gravity_vec_on_each_element
!
      type(node_data), intent(in) :: node
      type(element_data), intent(in) :: ele
      type(phys_data),    intent(in) :: nod_fld
      type(fluid_property), intent(in) :: fl_prop
!
      integer(kind = kint), intent(in) :: k2, i_src1, i_src2
      real(kind = kreal), intent(in) :: ak_buo1(ele%numele)
      real(kind = kreal), intent(in) ::  ak_buo2(ele%numele)
!
      real(kind = kreal), intent(inout) :: vect_e(ele%numele,3)
!
!
      if(fl_prop%i_order_radial_g .eq. iflag_const_g) then
        call const_double_gvec_each_element(node%numnod, ele%numele,    &
     &      ele%nnod_4_ele, ele%ie, np_smp, ele%istack_ele_smp,         &
     &      k2, i_src1, i_src2, nod_fld%ntot_phys, nod_fld%d_fld,       &
     &      fl_prop%grav, ak_buo1, ak_buo2, vect_e)
      else
        call radial_double_gvec_each_element(node%numnod, ele%numele,   &
     &      ele%nnod_4_ele, ele%ie, np_smp, ele%istack_ele_smp,         &
     &      node%xx, node%rr, k2, i_src1, i_src2,                       &
     &      nod_fld%ntot_phys, nod_fld%d_fld,                           &
     &      fl_prop%i_order_radial_g, ak_buo1, ak_buo2, vect_e)
      end if
!
      end subroutine set_double_gvec_each_ele
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_gravity_on_each_ele(node, ele, nod_fld, fl_prop,   &
     &                                 k2, nd, i_field, ak_buo, buo_e)
!
      use gravity_scl_on_each_element
!
      type(node_data), intent(in) :: node
      type(element_data), intent(in) :: ele
      type(phys_data),    intent(in) :: nod_fld
      type(fluid_property), intent(in) :: fl_prop
!
      integer(kind = kint), intent(in) :: nd, k2, i_field
      real (kind=kreal), intent(in) :: ak_buo(ele%numele)
!
      real (kind=kreal), intent(inout) :: buo_e(ele%numele)
!
!
      if(fl_prop%i_order_radial_g .eq. iflag_const_g) then
        call const_g_each_element(node%numnod, ele%numele,              &
     &      ele%nnod_4_ele,  ele%ie, np_smp, ele%istack_ele_smp,        &
     &      nd, k2, i_field, nod_fld%ntot_phys, nod_fld%d_fld,          &
     &      fl_prop%grav, ak_buo, buo_e)
      else
        call radial_g_each_element(node%numnod, ele%numele,             &
     &      ele%nnod_4_ele, ele%ie, np_smp, ele%istack_ele_smp,         &
     &      node%xx, node%rr, nd, k2, i_field, nod_fld%ntot_phys,       &
     &      nod_fld%d_fld, fl_prop%i_order_radial_g, ak_buo, buo_e)
      end if
!
      end subroutine set_gravity_on_each_ele
!
!  ---------------------------------------------------------------------
!
      subroutine set_double_g_each_ele(node, ele, nod_fld, fl_prop,     &
     &          k2, nd, i_src1, i_src2, ak_buo1, ak_buo2, buo_e)
!
      use gravity_scl_on_each_element
!
      type(node_data), intent(in) :: node
      type(element_data), intent(in) :: ele
      type(phys_data),    intent(in) :: nod_fld
      type(fluid_property), intent(in) :: fl_prop
!
      integer(kind = kint), intent(in) :: nd, k2, i_src1, i_src2
      real(kind = kreal), intent(in) :: ak_buo1(ele%numele)
      real(kind = kreal), intent(in) :: ak_buo2(ele%numele)
      real(kind = kreal), intent(inout) :: buo_e(ele%numele)
!
!
      if(fl_prop%i_order_radial_g .eq. iflag_const_g) then
        call const_double_g_each_element                                &
     &     (node%numnod, ele%numele, ele%nnod_4_ele, ele%ie,            &
     &      np_smp, ele%istack_ele_smp, nd, k2,                         &
     &      i_src1, i_src2, nod_fld%ntot_phys, nod_fld%d_fld,           &
     &      fl_prop%grav, ak_buo1, ak_buo2, buo_e)
      else
        call radial_double_g_each_element                               &
     &     (node%numnod, ele%numele, ele%nnod_4_ele, ele%ie,            &
     &      np_smp, ele%istack_ele_smp, node%xx, node%rr, nd, k2,       &
     &      i_src1, i_src2, nod_fld%ntot_phys, nod_fld%d_fld,           &
     &      fl_prop%i_order_radial_g, ak_buo1, ak_buo2, buo_e)
      end if
!
      end subroutine set_double_g_each_ele
!
!  ---------------------------------------------------------------------
!
      end module gravity_vec_each_ele
