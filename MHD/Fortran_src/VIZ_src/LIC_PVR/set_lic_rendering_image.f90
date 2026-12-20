!>@file  set_lic_rendering_image.f90
!!       module set_lic_rendering_image
!!
!!@author H. Matsui
!!@date   Programmed in Aug., 2011
!
!> @brief Structures for position in the projection coordinate 
!!
!!@verbatim
!!      subroutine s_sort_LICs_by_type(num_lic, lic_pvr_c, PVR_sort)
!!        integer(kind = kint), intent(in) :: num_lic
!!        type(lic_pvr_control), intent(in) :: lic_pvr_c(num_lic)
!!        type(sort_PVRs_by_type), intent(inout) :: PVR_sort
!!      subroutine set_lic_rendering_and_image_pes(num_pe, num_lic,     &
!!     &          lic_pvr_c, PVR_sort, num_pvr_images, pvr_rgb)
!!        integer, intent(in) :: num_pe
!!        integer(kind = kint), intent(in) :: num_lic
!!        integer(kind = kint), intent(in) :: num_pvr_images
!!        type(lic_pvr_control), intent(in) :: lic_pvr_c(num_lic)
!!        type(sort_PVRs_by_type), intent(in) :: PVR_sort
!!        type(pvr_image_type), intent(inout) :: pvr_rgb(num_pvr_images)
!!@endverbatim
!
      module set_lic_rendering_image
!
      use m_precision
      use m_machine_parameter
      use m_constants
!
      use calypso_mpi
!
      use t_control_param_LIC
      use t_control_data_LIC_PVR
      use t_sort_PVRs_by_type
!
      implicit  none
!
      private :: set_lic_file_prefix
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine s_sort_LICs_by_type(num_lic, lic_pvr_c, PVR_sort)
!
      use cal_minmax_and_stacks
      use t_sort_PVRs_by_type
!
      integer(kind = kint), intent(in) :: num_lic
      type(lic_pvr_control), intent(in) :: lic_pvr_c(num_lic)
!
      type(sort_PVRs_by_type), intent(inout) :: PVR_sort
!
      integer(kind = kint) :: i_pvr, ntot
!
!
      do i_pvr = 1, num_lic
        call count_anaglyph_PVRs_by_type(lic_pvr_c(i_pvr)%lpvr_ctl,     &
     &                                   PVR_sort%nPVR_modes(1:6))
      end do
!
      call s_cal_total_and_stacks(isix, PVR_sort%nPVR_modes, izero,     &
     &    PVR_sort%istack_PVR_modes, ntot)
!
      PVR_sort%nPVR_modes(1:6) = 0
      do i_pvr = 1, num_lic
        call find_anaglyph_PVRs_by_type                                 &
     &     (lic_pvr_c(i_pvr)%lpvr_ctl, PVR_sort%istack_PVR_modes(0:6),  &
     &      PVR_sort%nPVR_modes(1:6), PVR_sort%ipvr_sorted(i_pvr))
      end do
!
      end subroutine s_sort_LICs_by_type
!
!  ---------------------------------------------------------------------
!
      subroutine set_lic_rendering_and_image_pes(num_pe, num_lic,       &
     &          lic_pvr_c, PVR_sort, num_pvr_images, pvr_rgb)
!
      use m_error_IDs
      use set_composition_pe_range
      use set_parallel_file_name
      use rendering_and_image_nums
      use delete_data_files
!
      integer, intent(in) :: num_pe
      integer(kind = kint), intent(in) :: num_lic
      integer(kind = kint), intent(in) :: num_pvr_images
!
      type(lic_pvr_control), intent(in) :: lic_pvr_c(num_lic)
      type(sort_PVRs_by_type), intent(in) :: PVR_sort
!
      type(pvr_image_type), intent(inout) :: pvr_rgb(num_pvr_images)
!
      integer(kind = kint) :: i_pvr, i_ctl, ist, ied, i
      logical :: flag_error
!
!
      call s_set_composition_pe_range                                   &
     &   (num_pe, num_lic, PVR_sort%istack_PVR_modes,                   &
     &    num_pvr_images, PVR_sort%istack_pvr_images, pvr_rgb)
!
      do i_ctl = 1, num_lic
        i_pvr = PVR_sort%ipvr_sorted(i_ctl)
        ist = PVR_sort%istack_pvr_images(i_pvr-1) + 1
        ied = PVR_sort%istack_pvr_images(i_pvr  )
        do i = ist, ied
          pvr_rgb(i_pvr)%id_pvr_transparent = 0
!
          pvr_rgb(i)%iflag_monitoring = 0
          if(yes_flag(lic_pvr_c(i_ctl)%lic_monitoring_ctl%charavalue))  &
     &                                  pvr_rgb(i)%iflag_monitoring = 1
          pvr_rgb(i)%pvr_prefix                                         &
     &     = set_lic_file_prefix(lic_pvr_c(i_ctl))
          pvr_rgb(i)%id_pvr_file_type                                   &
     &     = pvr_image_format_id(lic_pvr_c(i_ctl)%lic_image_format_ctl)
        end do
      end do
!
      flag_error = .FALSE.
      do i = 1, PVR_sort%istack_pvr_images(num_lic)
        if(check_file_writable(my_rank, pvr_rgb(i)%pvr_prefix)          &
     &                               .eqv. .FALSE.) flag_error = .TRUE.
      end do
      if(flag_error) call calypso_mpi_abort(ierr_VIZ,                   &
     &                  'Check Directory for PVR output')
!
!
      if(iflag_debug .eq. 0) return
!      if(my_rank .gt. 0) return
      write(*,*) 'ID, File, ouput_PE, end_composition_PE, Num_PE'
      do i_pvr = 1, num_pvr_images
        write(*,*) i_pvr, trim(pvr_rgb(i_pvr)%pvr_prefix), '  ',        &
     &             pvr_rgb(i_pvr)%irank_image_file, &
     &                               pvr_rgb(i_pvr)%irank_end_composit, &
     &                                 pvr_rgb(i_pvr)%npe_img_composit, &
     &                                 trim(pvr_rgb(i_pvr)%pvr_prefix)
      end do
!
      end subroutine set_lic_rendering_and_image_pes
!
!  ---------------------------------------------------------------------
!
      character(len = kchara) function set_lic_file_prefix(lic_pvr_c)
!
      type(lic_pvr_control), intent(in) :: lic_pvr_c
!
!
      if(lic_pvr_c%lic_image_prefix_ctl%iflag .gt. 0) then
        set_lic_file_prefix = lic_pvr_c%lic_image_prefix_ctl%charavalue
      else 
        set_lic_file_prefix = 'lic'
      end if
!
      end function set_lic_file_prefix
!
!  ---------------------------------------------------------------------
!
      end module set_lic_rendering_image
