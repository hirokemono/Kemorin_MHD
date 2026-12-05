!gravity_vec_on_each_element.f90
!      module gravity_vec_on_each_element
!
!      Written by H. Matsui on July, 2005
!      Modified by H. Matsui on May, 2009
!
!>@file   gravity_vec_on_each_element.f90
!!        module gravity_vec_on_each_element
!!
!>@author H. Matsui
!>@date   Written by H. Matsui on July, 2005
!!         Modified by H. Matsui on May, 2009
!!
!>@brief Buoyancies at each element for FEM_MHD
!!
!!@verbatim
!!      subroutine const_gvec_each_element                              &
!!     &        (numnod, numele, nnod_4_ele, ie, np_smp, iele_smp_stack,&
!!     &         k2, i_field, ntot_comp, d_nod, grav, ak_buo, vect_e)
!!      subroutine radial_gvec_each_element                             &
!!     &        (numnod, numele, nnod_4_ele, ie, np_smp, iele_smp_stack,&
!!     &         xx, radius, k2, i_field, ntot_comp, d_nod,             &
!!     &         i_order, ak_buo, vect_e)
!!        integer(kind = kint), intent(in) :: numnod, numele, nnod_4_ele
!!        integer(kind = kint), intent(in) :: ie(numele,nnod_4_ele)
!!        integer(kind = kint), intent(in) :: np_smp
!!        integer(kind = kint), intent(in) :: iele_smp_stack(0:np_smp)
!!        real(kind = kreal), intent(in) :: xx(numnod,3)
!!        real(kind = kreal), intent(in) :: radius(numnod)
!!        integer(kind = kint), intent(in) :: k2, i_field
!!        integer(kind = kint), intent(in) :: ntot_comp
!!        real(kind = kreal), intent(in) :: d_nod(numnod,ntot_comp)
!!        integer(kind = kint), intent(in) :: i_order
!!        real(kind = kreal), intent(in) :: grav(3)
!!        real(kind = kreal), intent(in) :: ak_buo(numele)
!!        real(kind = kreal), intent(inout) :: vect_e(numele,3)
!!
!!      subroutine const_double_gvec_each_element                       &
!!     &        (numnod, numele, nnod_4_ele, ie, np_smp, iele_smp_stack,&
!!     &         k2, i_src1, i_src2, ntot_comp, d_nod, grav,            &
!!     &         ak_buo1, ak_buo2, vect_e)
!!      subroutine radial_double_gvec_each_element                      &
!!     &        (numnod, numele, nnod_4_ele, ie, np_smp, iele_smp_stack,&
!!     &         xx, radius, k2, i_src1, i_src2, ntot_comp, d_nod,      &
!!     &         i_order, ak_buo1, ak_buo2, vect_e)
!!        integer(kind = kint), intent(in) :: numnod, numele, nnod_4_ele
!!        integer(kind = kint), intent(in) :: ie(numele,nnod_4_ele)
!!        integer(kind = kint), intent(in) :: np_smp
!!        integer(kind = kint), intent(in) :: iele_smp_stack(0:np_smp)
!!        real(kind = kreal), intent(in) :: xx(numnod,3)
!!        real(kind = kreal), intent(in) :: radius(numnod)
!!        integer(kind = kint), intent(in) :: k2, i_src1, i_src2
!!        integer(kind = kint), intent(in) :: ntot_comp
!!        real(kind = kreal), intent(in) :: d_nod(numnod,ntot_comp)
!!        integer(kind = kint), intent(in) :: i_order
!!        real(kind = kreal), intent(in) :: grav(3)
!!        real(kind = kreal), intent(in) :: ak_buo1(numele)
!!        real(kind = kreal), intent(in) :: ak_buo2(numele)
!!        real(kind = kreal), intent(inout) :: vect_e(numele,3)
!!@endverbatim
!
      module gravity_vec_on_each_element
!
      use m_precision
!
      implicit none
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine const_gvec_each_element                                &
     &         (numnod, numele, nnod_4_ele, ie, np_smp, iele_smp_stack, &
     &          k2, i_field, ntot_comp, d_nod, grav, ak_buo, vect_e)
!
      integer(kind = kint), intent(in) :: numnod, numele, nnod_4_ele
      integer(kind = kint), intent(in) :: ie(numele,nnod_4_ele)
      integer(kind = kint), intent(in) :: np_smp
      integer(kind = kint), intent(in) :: iele_smp_stack(0:np_smp)
!
      integer(kind = kint), intent(in) :: k2, i_field
      integer(kind = kint), intent(in) :: ntot_comp
      real(kind = kreal), intent(in) :: d_nod(numnod,ntot_comp)
      real(kind = kreal), intent(in) :: ak_buo(numele)
      real(kind = kreal), intent(in) :: grav(3)
!
      real(kind = kreal), intent(inout) :: vect_e(numele,3)
!
      integer(kind = kint) :: iproc, inod, iele
      integer(kind = kint) :: ist, ied
!
!
!$omp parallel do private(iele,inod,ist,ied) 
       do iproc = 1, np_smp
         ist = iele_smp_stack(iproc-1) + 1
         ied = iele_smp_stack(iproc)
!cdir nodep
         do iele = ist, ied
           inod = ie(iele,k2)
           vect_e(iele,1) = ak_buo(iele)*grav(1) * d_nod(inod,i_field)
           vect_e(iele,2) = ak_buo(iele)*grav(2) * d_nod(inod,i_field)
           vect_e(iele,3) = ak_buo(iele)*grav(3) * d_nod(inod,i_field)
         end do
       end do
!$omp end parallel do
!
      end subroutine const_gvec_each_element
!
!  ---------------------------------------------------------------------
!
      subroutine radial_gvec_each_element                               &
     &         (numnod, numele, nnod_4_ele, ie, np_smp, iele_smp_stack, &
     &          xx, radius, k2, i_field, ntot_comp, d_nod,              &
     &          i_order, ak_buo, vect_e)
!
      integer(kind = kint), intent(in) :: numnod, numele, nnod_4_ele
      integer(kind = kint), intent(in) :: ie(numele,nnod_4_ele)
      integer(kind = kint), intent(in) :: np_smp
      integer(kind = kint), intent(in) :: iele_smp_stack(0:np_smp)
      real(kind = kreal), intent(in) :: xx(numnod,3)
      real(kind = kreal), intent(in) :: radius(numnod)
!
      integer(kind = kint), intent(in) :: k2, i_field
      integer(kind = kint), intent(in) :: ntot_comp
      real(kind = kreal), intent(in) :: d_nod(numnod,ntot_comp)
      integer(kind = kint), intent(in) :: i_order
      real(kind = kreal), intent(in) :: ak_buo(numele)
!
      real(kind = kreal), intent(inout) :: vect_e(numele,3)
!
      integer(kind = kint) :: iproc, inod, iele
      integer(kind = kint) :: ist, ied
!
!
!$omp parallel do private(iele,inod,ist,ied) 
       do iproc = 1, np_smp
         ist = iele_smp_stack(iproc-1) + 1
         ied = iele_smp_stack(iproc)
!cdir nodep
         do iele = ist, ied
           inod = ie(iele,k2)
           vect_e(iele,1) = ak_buo(iele) * d_nod(inod,i_field)          &
     &                     * xx(inod,1) * radius(inod)**(i_order-1)
           vect_e(iele,2) = ak_buo(iele) * d_nod(inod,i_field)          &
     &                     * xx(inod,2) * radius(inod)**(i_order-1)  
           vect_e(iele,3) = ak_buo(iele) * d_nod(inod,i_field)          &
     &                     * xx(inod,3) * radius(inod)**(i_order-1)
         end do
       end do
!$omp end parallel do
!
      end subroutine radial_gvec_each_element
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine const_double_gvec_each_element                         &
     &         (numnod, numele, nnod_4_ele, ie, np_smp, iele_smp_stack, &
     &          k2, i_src1, i_src2, ntot_comp, d_nod, grav,             &
     &          ak_buo1, ak_buo2, vect_e)
!
      integer(kind = kint), intent(in) :: numnod, numele, nnod_4_ele
      integer(kind = kint), intent(in) :: ie(numele,nnod_4_ele)
      integer(kind = kint), intent(in) :: np_smp
      integer(kind = kint), intent(in) :: iele_smp_stack(0:np_smp)
!
      integer(kind = kint), intent(in) :: k2, i_src1, i_src2
      integer(kind = kint), intent(in) :: ntot_comp
      real(kind = kreal), intent(in) :: d_nod(numnod,ntot_comp)
      real(kind = kreal), intent(in) :: ak_buo1(numele), ak_buo2(numele)
      real(kind = kreal), intent(in) :: grav(3)
!
      real(kind = kreal), intent(inout) :: vect_e(numele,3)
!
      integer(kind = kint) :: iproc, inod, iele
      integer(kind = kint) :: ist, ied
!
!
!$omp parallel do private(iele,inod,ist,ied) 
       do iproc = 1, np_smp
         ist = iele_smp_stack(iproc-1) + 1
         ied = iele_smp_stack(iproc)
!cdir nodep
         do iele = ist, ied
           inod = ie(iele,k2)
           vect_e(iele,1) = (ak_buo1(iele) * d_nod(inod,i_src1)         &
     &                     + ak_buo2(iele) * d_nod(inod,i_src2))        &
     &                      * grav(1)
           vect_e(iele,2) = (ak_buo1(iele) * d_nod(inod,i_src1)         &
     &                     + ak_buo2(iele) * d_nod(inod,i_src2))        &
     &                      * grav(2)
           vect_e(iele,3) = (ak_buo1(iele) * d_nod(inod,i_src1)         &
     &                     + ak_buo2(iele) * d_nod(inod,i_src2))        &
     &                      * grav(3)
         end do
       end do
!$omp end parallel do
!
      end subroutine const_double_gvec_each_element
!
!  ---------------------------------------------------------------------
!
      subroutine radial_double_gvec_each_element                        &
     &         (numnod, numele, nnod_4_ele, ie, np_smp, iele_smp_stack, &
     &          xx, radius, k2, i_src1, i_src2, ntot_comp, d_nod,       &
     &          i_order, ak_buo1, ak_buo2, vect_e)
!
      integer(kind = kint), intent(in) :: numnod, numele, nnod_4_ele
      integer(kind = kint), intent(in) :: ie(numele,nnod_4_ele)
      integer(kind = kint), intent(in) :: np_smp
      integer(kind = kint), intent(in) :: iele_smp_stack(0:np_smp)
      real(kind = kreal), intent(in) :: xx(numnod,3)
      real(kind = kreal), intent(in) :: radius(numnod)
!
      integer(kind = kint), intent(in) :: k2, i_src1, i_src2
      integer(kind = kint), intent(in) :: ntot_comp
      real(kind = kreal), intent(in) :: d_nod(numnod,ntot_comp)
      integer(kind = kint), intent(in) :: i_order
      real(kind = kreal), intent(in) :: ak_buo1(numele)
      real(kind = kreal), intent(in) :: ak_buo2(numele)
!
      real(kind = kreal), intent(inout) :: vect_e(numele,3)
!
      integer(kind = kint) :: iproc, inod, iele
      integer(kind = kint) :: ist, ied
!
!
!$omp parallel do private(iele,inod,ist,ied) 
       do iproc = 1, np_smp
         ist = iele_smp_stack(iproc-1) + 1
         ied = iele_smp_stack(iproc)
!cdir nodep
         do iele = ist, ied
           inod = ie(iele,k2)
           vect_e(iele,1) = (ak_buo1(iele) * d_nod(inod,i_src1)         &
     &                     + ak_buo2(iele) * d_nod(inod,i_src2))        &
     &                      * xx(inod,1) * radius(inod)**(i_order-1)
           vect_e(iele,2) = (ak_buo1(iele) * d_nod(inod,i_src1)         &
     &                     + ak_buo2(iele) * d_nod(inod,i_src2))        &
     &                      * xx(inod,2) * radius(inod)**(i_order-1)
           vect_e(iele,3) = (ak_buo1(iele) * d_nod(inod,i_src1)         &
     &                     + ak_buo2(iele) * d_nod(inod,i_src2))        &
     &                      * xx(inod,3) * radius(inod)**(i_order-1)
         end do
       end do
!$omp end parallel do
!
      end subroutine radial_double_gvec_each_element
!
!  ---------------------------------------------------------------------
!
      end module gravity_vec_on_each_element
