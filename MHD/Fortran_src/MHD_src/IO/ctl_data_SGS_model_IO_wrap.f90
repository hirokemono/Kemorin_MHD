!>@file   ctl_data_SGS_model_IO_wrap.f90
!!        module ctl_data_SGS_model_IO_wrap
!!
!!@author H. Matsui
!!@date Programmed in July, 2007
!!
!>@brief  control block IO for repartition for visuzlization
!!
!!@verbatim
!!      subroutine sel_read_SGS_model_ctl(id_ctl, hd_block,             &
!!     &                                  file_name, sgs_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: icount
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(inout) :: file_name
!!        type(SGS_model_control), intent(inout), target :: sgs_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!        logical, intent(inout) :: error_file
!!
!!      subroutine sel_write_SGS_model_ctl(id_ctl, hd_block, file_name, &
!!     &                                   sgs_ctl, c_buf)
!!        integer(kind = kint), intent(in) :: id_ctl
!!        character(len=kchara), intent(in) :: hd_block
!!        character(len=kchara), intent(in) :: file_name
!!        type(SGS_model_control), intent(inout), target :: sgs_ctl
!!        type(buffer_for_control), intent(inout)  :: c_buf
!!
!!!!!!!!!  SGS Model !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!     SGS_model_ctl: gradient.........nonlinear gradient model
!!                    similarity.......Similarity model
!!                    dynamic..........Dynamic model
!!                    dynamic_similarity..Dynamic similarity model
!!     filtering_scheme_ctl:   line....filtering along each directrion
!!                             3d......filtering using 3-dimensional table
!!                             3d-smp..filtering using 3-dimensional on SMP model
!!     diff_coef_mode_ctl:     whole_domain.....lead one constant for whole domain
!!                             layerd...........lead one constant for each layer
!!     negative_clip_ctl:      none.............use negative model coefficient
!!                             zero.............set model coefs to 0 if it is neagative
!!                             keep.............keep previous coefs if it is neagative
!!     direction_marging_ctl:  lsq........... ..taking LSQ over directions
!!                             average..........average over directions
!!                             weighting........weighting average by correlation
!!     SGS_perturbation_ctl:   perturbation model for temperature and composition
!!                             none...use temperature
!!                             reference...use given reference temperature
!!                             average.....use average of aphere or plane
!!     model_coef_type_ctl:       Selection of model coefficient type
!!                             field:      Intergrate model coefficients all directions
!!                             components: Use model coefficients for each components
!!     model_coef_coordinate_ctl: Selection of Cooredinate system for dynamic model
!!                             Certecian:   use Certecian   coordinate
!!                             Spherical:   use Spherical   coordinate
!!                             Cylindrical: use Cylindrical coordinate
!!
!!     SGS_buoyancy_Csim_usage::   
!!                             volume: use volume average
!!                             zonal: use zonal average
!!                             sphere: use sphere average
!!
!!    filter_file_prefix:  header name for filter data
!!
!!
!!    3d_filtering_ctl
!!      whole_area:   filtering groups for whole domain
!!      fluid_area:   filtering groups for fluid region
!!
!!    filter_4_eqs_ctl:   filtering area for each equation
!!                      (whole_filtering of fluid filtering)
!!          momentum_filter_ctl:     momentum equation
!!          heat_filter_ctl:         heat equation
!!          induction_filter_ctl:    inducition equation
!!
!!    layering_data_ctl:  layering type for dynamic model
!!                      start_end... indicate start and end element ID by group
!!                      explicit...  set elements by element groups explicitly
!!                      ele_group_list...  set elements by element group list
!!    num_layer_grp_ctl:    num. of group for layering
!!        grp_stack_each_layer_ctl:  end layer group for each coefs
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!!@endverbatim
!
      module ctl_data_SGS_model_IO_wrap
!
      use iso_c_binding
!
      use m_precision
      use m_constants
      use t_ctl_data_SGS_model
!
      implicit  none
!
      private :: read_ctl_block_SGS_model_c
      private :: read_ctl_file_SGS_model_c
!
      private :: set_sgs_ctl_flag_c
      private :: exit_sgs_ctl_flag_c
      private :: read_sgs_ctl_c
      private :: write_sgs_ctl_c
      private :: init_sgs_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      contains
!
!  ---------------------------------------------------------------------
!
      subroutine sel_read_SGS_model_ctl(id_ctl, hd_block,               &
     &                                  file_name, sgs_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      character(len=kchara), intent(inout) :: file_name
      type(SGS_model_control), intent(inout), target :: sgs_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
      call select_read_control_block(iminus, id_ctl, hd_block,          &
     &                               file_name, c_loc(sgs_ctl), c_buf,  &
     &                               read_ctl_file_SGS_model_c,         &
     &                               read_ctl_block_SGS_model_c)
!
      end subroutine sel_read_SGS_model_ctl
!
!  ---------------------------------------------------------------------
!
      subroutine sel_write_SGS_model_ctl(id_ctl, hd_block, file_name,   &
     &                                   sgs_ctl, c_buf)
!
      use select_control_block_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
      character(len=kchara), intent(in) :: file_name
      type(SGS_model_control), intent(in), target :: sgs_ctl
!
      type(buffer_for_control), intent(inout)  :: c_buf
!
!
     call select_write_control_block(iminus, id_ctl, hd_block,          &
    &                                file_name, c_loc(sgs_ctl), c_buf,  &
    &                                write_sgs_ctl_c,                   &
    &                                exit_sgs_ctl_flag_c)
!
      end subroutine sel_write_SGS_model_ctl
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_file_SGS_model_c(hd_block, blk_ptr, c_buf)
!
      use control_file_IO_wrapper
!
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout) :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_control_file(hd_block, blk_ptr, c_buf,                  &
     &                       read_ctl_block_SGS_model_c,                &
     &                       init_sgs_ctl_label_c,                      &
     &                       exit_sgs_ctl_flag_c)
!
      end subroutine read_ctl_file_SGS_model_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_ctl_block_SGS_model_c(id_ctl, hd_block,          &
     &                                      blk_ptr, c_buf)
!
      use control_block_IO_wrapper
!
      integer(kind = kint), intent(in) :: id_ctl
      character(len=kchara), intent(in) :: hd_block
!
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
!
      call read_control_block_loop(id_ctl, hd_block, blk_ptr, c_buf,    &
     &                             read_sgs_ctl_c,                      &
     &                             set_sgs_ctl_flag_c,                  &
     &                             exit_sgs_ctl_flag_c)
!
      end subroutine read_ctl_block_SGS_model_c
!
!  ---------------------------------------------------------------------
!  ---------------------------------------------------------------------
!
      subroutine set_sgs_ctl_flag_c(flag, blk_ptr)
!
      logical, intent(in) :: flag
      type(c_ptr) :: blk_ptr
!
      type(SGS_model_control), pointer :: sgs_ctl
!
      call c_f_pointer(blk_ptr, sgs_ctl)
      sgs_ctl%flag_sgs_ctl = flag
!
      end subroutine set_sgs_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      logical function exit_sgs_ctl_flag_c(blk_ptr)
!
      type(c_ptr) :: blk_ptr
      type(SGS_model_control), pointer :: sgs_ctl
!
      call c_f_pointer(blk_ptr, sgs_ctl)
      exit_sgs_ctl_flag_c = sgs_ctl%flag_sgs_ctl
!
      end function exit_sgs_ctl_flag_c
!
!  ---------------------------------------------------------------------
!
      subroutine read_sgs_ctl_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_SGS_model_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(SGS_model_control), pointer :: sgs_ctl
!
      call c_f_pointer(blk_ptr, sgs_ctl)
      call read_sgs_ctl(id_ctl, sgs_ctl, c_buf)
!
      end subroutine read_sgs_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine write_sgs_ctl_c(id_ctl, blk_ptr, c_buf)
!
      use ctl_data_SGS_model_IO
!
      integer(kind = kint), intent(in) :: id_ctl
      type(buffer_for_control), intent(inout)  :: c_buf
      type(c_ptr) :: blk_ptr
!
      type(SGS_model_control), pointer :: sgs_ctl
!
      call c_f_pointer(blk_ptr, sgs_ctl)
      call sel_write_SGS_model_ctl(id_control, hd_sgs_ctl,              &
     &                             sgs_ctl_file_name, sgs_ctl, c_buf)
!
      end subroutine write_sgs_ctl_c
!
!  ---------------------------------------------------------------------
!
      subroutine init_sgs_ctl_label_c(hd_block, blk_ptr)
!
      use ctl_data_SGS_model_IO
!
      character(len=kchara), intent(in) :: hd_block
      type(c_ptr) :: blk_ptr
!
      type(SGS_model_control), pointer :: sgs_ctl
!
      call c_f_pointer(blk_ptr, sgs_ctl)
      call init_sgs_ctl_label(hd_block, sgs_ctl)
!
      end subroutine init_sgs_ctl_label_c
!
!  ---------------------------------------------------------------------
!
      end module ctl_data_SGS_model_IO_wrap
