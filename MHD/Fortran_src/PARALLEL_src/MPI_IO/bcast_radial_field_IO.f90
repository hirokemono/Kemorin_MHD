!> @file  bcast_radial_field_IO.f90
!!      module bcast_radial_field_IO
!!
!! @author  H. Matsui
!! @date Programmed in June, 2013
!
!> @brief Broadcast read radial field data from file
!!
!!@verbatim
!!      subroutine s_bcast_radial_field_IO(i_root, r_fld_IO)
!!        integer, intent(in) :: i_root
!!        type(radial_field_IO), intent(inout) :: r_fld_IO
!!@endverbatim
      module bcast_radial_field_IO
!
      use m_precision
!
      implicit none
!
! -------------------------------------------------------------------
!
      contains
!
! -------------------------------------------------------------------
!
      subroutine s_bcast_radial_field_IO(i_root, r_fld_IO)
!
      use t_radial_field_data_IO
      use calypso_mpi_char
      use calypso_mpi_int
      use calypso_mpi_real
!
      integer, intent(in) :: i_root
      type(radial_field_IO), intent(inout) :: r_fld_IO
!
      integer(kind = kint_gl) :: len8
!
!
      call calypso_mpi_bcast_one_int(r_fld_IO%nri_IO,         i_root)
      call calypso_mpi_bcast_one_int(r_fld_IO%num_r_fld_IO,   i_root)
      call calypso_mpi_bcast_one_int(r_fld_IO%ntot_r_comp_IO, i_root)
!
      if(my_rank .ne. i_root) then
        call alloc_radial_fld_name_IO(r_fld_IO)
        call alloc_radial_fld_data_IO(r_fld_IO)
      end if
!
      len8 = r_fld_IO%num_r_fld_IO + 1
      call calypso_mpi_bcast_int(r_fld_IO%istack_r_comp_IO,             &
     &                           len8, i_root)
!
      if(r_fld_IO%num_r_fld_IO .gt. 0) then
        len8 = r_fld_IO%num_r_fld_IO
        call calypso_mpi_bcast_int(r_fld_IO%num_r_comp_IO,              &
     &                             len8, i_root)
        call calypso_mpi_bcast_int(r_fld_IO%l_radial_field,             &
     &                             len8, i_root)
        call calypso_mpi_bcast_int(r_fld_IO%m_radial_field,             &
     &                             len8, i_root)
!
        len8 = kchara * len8
        call calypso_mpi_bcast_character(r_fld_IO%radial_fld_name,      &
     &                                   len8, i_root)
      end if
!
      len8 = r_fld_IO%nri_IO * r_fld_IO%ntot_r_comp_IO
      call calypso_mpi_bcast_real(r_fld_IO%radial_fld_IO, len8, i_root)
!
      end subroutine s_bcast_radial_field_IO
!
! -------------------------------------------------------------------
!
      end module bcast_radial_field_IO