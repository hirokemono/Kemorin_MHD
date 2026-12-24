!>@file   t_ctl_data_ele_layering.f90
!!        module t_ctl_data_ele_layering
!!
!!@author H. Matsui
!!@date Programmed in Nov., 2009
!!
!>@brief  Structure for reading parameters for radial grouping
!!
!!@verbatim
!!      integer(kind = kint)                                            &
!!     &             function max_label_ele_layers_ctl(length_base)
!!        integer(kind = kint), intent(in) :: length_base
!!      subroutine init_ele_layers_ctl_label(hd_block, elayer_ctl)
!!      subroutine read_ele_layers_control(hd_block, elayer_ctl, c_buf)
!!        character(len=kchara), intent(in) :: hd_block
!!        type(layering_control), intent(inout) :: elayer_ctl
!!        type(buffer_for_control), intent(inout) :: c_buf
!!      subroutine write_ele_layers_control(elayer_ctl, c_buf)
!!        type(layering_control), intent(in) :: elayer_ctl
!!        type(buffer_for_control), intent(inout) :: c_buf
!!      subroutine dealloc_ctl_data_ele_layering(elayer_ctl)
!!        type(layering_control), intent(inout) :: elayer_ctl
!!
!! -- example of parameters -----------------------------------------
!!
!!  Define by number and starting group of element group list
!!
!!      begin dynamic_model_layer_ctl
!!        layering_data_ctl     ele_group_list
!!        num_layering_grp_ctl     8
!!        start_layering_grp_name_ctl  fluid_layer_1
!!        num_fl_layer_grp_ctl     8
!!        start_fl_layer_grp_name_ctl  fluid_layer_1
!!      end dynamic_model_layer_ctl
!!
!!  Define by explicit element group list
!!
!!      begin dynamic_model_layer_ctl
!!        layering_data_ctl     explicit
!!        array grp_stack_each_layer_ctl
!!          grp_stack_each_layer_ctl  2
!!          grp_stack_each_layer_ctl  4
!!          grp_stack_each_layer_ctl  6
!!          grp_stack_each_layer_ctl  8
!!        end array grp_stack_each_layer_ctl
!!
!!        array layer_grp_name_ctl
!!          layer_grp_name_ctl    fluid_layer_1   end
!!          layer_grp_name_ctl    fluid_layer_2   end
!!          layer_grp_name_ctl    fluid_layer_3   end
!!          layer_grp_name_ctl    fluid_layer_4   end
!!          layer_grp_name_ctl    fluid_layer_5   end
!!          layer_grp_name_ctl    fluid_layer_6   end
!!          layer_grp_name_ctl    fluid_layer_7   end
!!          layer_grp_name_ctl    fluid_layer_8   end
!!        end array layer_grp_name_ctl
!!      end dynamic_model_layer_ctl
!!
!!  Define by start and end element address
!!
!!      begin dynamic_model_layer_ctl
!!        layering_data_ctl     start_end
!!      end dynamic_model_layer_ctl
!!
!! ----------------------------------------------------------------------
!!@endverbatim
!
      module t_ctl_data_ele_layering
!
      use m_precision
      use m_constants
      use t_read_control_elements
      use t_control_array_character
      use t_control_array_integer
!
      implicit  none
!
!
!>     Structure for element layering
      type layering_control
!>        Block name
        character(len=kchara) :: block_name = 'SGS_control'
!
!>        Structure for group type
        type(read_character_item) :: layering_grp_type_ctl
!
!>        Structure for layering group names
!!@n        layer_grp_name_ctl%num:   Number of layering group
!!@n        layer_grp_name_ctl%c_tbl: layering group names
        type(ctl_array_chara) :: layer_grp_name_ctl
!
!>        Structure for layering stacks
!!@n        igrp_stack_layer_ctl%ivec: layering stack array
        type(ctl_array_int) :: igrp_stack_layer_ctl
!
!>        Structure for number of group to start
        type(read_integer_item) :: num_layering_grp_ctl
!>        Structure for number of fluid group to start
        type(read_integer_item) :: num_fl_layer_grp_ctl
!>        Structure for group to start
        type(read_character_item) :: start_layering_grp_name_ctl
!>        Structure for fluid group to start
        type(read_character_item) :: start_fl_layer_grp_name_ctl
!
!>        Structure for number of groups on sphere
        type(read_integer_item) :: ngrp_SGS_on_sphere_ctl
!
        integer (kind=kint) :: i_dynamic_layers = 0
      end type layering_control
!
!    labels for layering parameteres
!
      character(len=kchara), parameter :: hd_layering_data_ctl          &
     &                        = 'layering_data_ctl'
      character(len=kchara), parameter :: hd_ntotal_layer_grp_ctl       &
     &                        = 'layer_grp_name_ctl'
      character(len=kchara), parameter :: hd_num_layer_grp_ctl          &
     &                        = 'grp_stack_each_layer_ctl'
!
      character(len=kchara), parameter :: hd_num_SGS_ele_grp            &
     &                        = 'num_layering_grp_ctl'
      character(len=kchara), parameter :: hd_start_SGS_ele_grp_name     &
     &                        = 'start_layering_grp_name_ctl'
      character(len=kchara), parameter :: hd_num_SGS_fluid_grp          &
     &                        = 'num_fl_layer_grp_ctl'
      character(len=kchara), parameter :: hd_start_SGS_fluid_grp_name   &
     &                        = 'start_fl_layer_grp_name_ctl'
!
      character(len=kchara), parameter :: hd_ngrp_SGS_on_sphere         &
     &                        = 'ngrp_SGS_on_sphere_ctl'
!
      private :: hd_layering_data_ctl, hd_ntotal_layer_grp_ctl
      private :: hd_num_layer_grp_ctl
!
      private :: hd_num_SGS_ele_grp, hd_start_SGS_ele_grp_name
      private :: hd_num_SGS_fluid_grp, hd_start_SGS_fluid_grp_name
      private :: hd_ngrp_SGS_on_sphere
!
! -----------------------------------------------------------------------
!
      contains
!
! -----------------------------------------------------------------------
!
      subroutine read_ele_layers_control(hd_block, elayer_ctl, c_buf)
!
      use m_machine_parameter
      use skip_comment_f
!
      character(len=kchara), intent(in) :: hd_block
!
      type(layering_control), intent(inout) :: elayer_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
!
      if(check_begin_flag(c_buf, hd_block) .eqv. .FALSE.) return
      if(elayer_ctl%i_dynamic_layers .gt. 0) return
      do
        call load_one_line_from_control(c_buf%id_file, hd_block, c_buf)
        if(c_buf%iend .gt. 0) exit
        if(check_end_flag(c_buf, hd_block)) exit
!
        call read_control_array_c1                                      &
     &     (c_buf%id_file, hd_ntotal_layer_grp_ctl,                     &
     &      elayer_ctl%layer_grp_name_ctl, c_buf)
!
        call read_control_array_i1(c_buf%id_file, hd_num_layer_grp_ctl, &
     &                          elayer_ctl%igrp_stack_layer_ctl, c_buf)
!
!
        call read_integer_ctl_type(c_buf, hd_num_SGS_ele_grp,           &
     &      elayer_ctl%num_layering_grp_ctl)
        call read_integer_ctl_type(c_buf, hd_num_SGS_fluid_grp,         &
     &      elayer_ctl%num_fl_layer_grp_ctl)
!
        call read_integer_ctl_type(c_buf, hd_ngrp_SGS_on_sphere,        &
     &      elayer_ctl%ngrp_SGS_on_sphere_ctl)
!
!
        call read_chara_ctl_type(c_buf, hd_layering_data_ctl,           &
     &      elayer_ctl%layering_grp_type_ctl)
        call read_chara_ctl_type(c_buf, hd_start_SGS_ele_grp_name,      &
     &      elayer_ctl%start_layering_grp_name_ctl)
        call read_chara_ctl_type(c_buf, hd_start_SGS_fluid_grp_name,    &
     &      elayer_ctl%start_fl_layer_grp_name_ctl)
      end do
      elayer_ctl%i_dynamic_layers = 1
!
      end subroutine read_ele_layers_control
!
!   --------------------------------------------------------------------
!
      subroutine write_ele_layers_control(elayer_ctl, c_buf)
!
      use m_machine_parameter
      use skip_comment_f
      use write_control_elements
!
      type(layering_control), intent(in) :: elayer_ctl
      type(buffer_for_control), intent(inout) :: c_buf
!
      integer(kind = kint) :: maxlen = 0
!
!
      if(elayer_ctl%i_dynamic_layers .le. 0) return
!
      maxlen = max_label_ele_layers_ctl(izero)
!
      c_buf%level = write_begin_flag_for_ctl(c_buf%id_file,c_buf%level, &
     &                                       elayer_ctl%block_name)
      call write_control_array_c1(c_buf%id_file, c_buf%level,           &
     &                            elayer_ctl%layer_grp_name_ctl)
!
      call write_control_array_i1(c_buf%id_file, c_buf%level,           &
     &                            elayer_ctl%igrp_stack_layer_ctl)
!
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            elayer_ctl%num_layering_grp_ctl)
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            elayer_ctl%num_fl_layer_grp_ctl)
!
      call write_integer_ctl_type(c_buf%id_file, c_buf%level, maxlen,   &
     &                            elayer_ctl%ngrp_SGS_on_sphere_ctl)
!
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          elayer_ctl%layering_grp_type_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          elayer_ctl%start_layering_grp_name_ctl)
      call write_chara_ctl_type(c_buf%id_file, c_buf%level, maxlen,     &
     &                          elayer_ctl%start_fl_layer_grp_name_ctl)
      c_buf%level =  write_end_flag_for_ctl(c_buf%id_file, c_buf%level, &
     &                                      elayer_ctl%block_name)
!
      end subroutine write_ele_layers_control
!
!   --------------------------------------------------------------------
!
      integer(kind = kint)                                              &
     &             function max_label_ele_layers_ctl(length_base)
!
      integer(kind = kint), intent(in) :: length_base
      integer(kind = kint) :: maxlen
!
      maxlen = length_base
      maxlen = max(maxlen, len_trim(hd_num_SGS_ele_grp))
      maxlen = max(maxlen, len_trim(hd_num_SGS_fluid_grp))
      maxlen = max(maxlen, len_trim(hd_ngrp_SGS_on_sphere))
      maxlen = max(maxlen, len_trim(hd_layering_data_ctl))
      maxlen = max(maxlen, len_trim(hd_start_SGS_ele_grp_name))
      maxlen = max(maxlen, len_trim(hd_start_SGS_fluid_grp_name))
!
      max_label_ele_layers_ctl = maxlen
!
      end function max_label_ele_layers_ctl
!
!   --------------------------------------------------------------------
!
      subroutine init_ele_layers_ctl_label(hd_block, elayer_ctl)
!
      character(len=kchara), intent(in) :: hd_block
      type(layering_control), intent(inout) :: elayer_ctl
!
!
      elayer_ctl%block_name = hd_block
!
        call init_chara_ctl_array_label(hd_ntotal_layer_grp_ctl,        &
     &      elayer_ctl%layer_grp_name_ctl)
!
        call init_int_ctl_array_label(hd_num_layer_grp_ctl,             &
     &      elayer_ctl%igrp_stack_layer_ctl)
!
!
        call init_int_ctl_item_label(hd_num_SGS_ele_grp,                &
     &      elayer_ctl%num_layering_grp_ctl)
        call init_int_ctl_item_label(hd_num_SGS_fluid_grp,              &
     &      elayer_ctl%num_fl_layer_grp_ctl)
!
        call init_int_ctl_item_label(hd_ngrp_SGS_on_sphere,             &
     &      elayer_ctl%ngrp_SGS_on_sphere_ctl)
!
        call init_chara_ctl_item_label(hd_layering_data_ctl,            &
     &      elayer_ctl%layering_grp_type_ctl)
        call init_chara_ctl_item_label(hd_start_SGS_ele_grp_name,       &
     &      elayer_ctl%start_layering_grp_name_ctl)
        call init_chara_ctl_item_label(hd_start_SGS_fluid_grp_name,     &
     &      elayer_ctl%start_fl_layer_grp_name_ctl)
!
      end subroutine init_ele_layers_ctl_label
!
!   --------------------------------------------------------------------
!
      subroutine dealloc_ctl_data_ele_layering(elayer_ctl)
!
      type(layering_control), intent(inout) :: elayer_ctl
!
!
      call dealloc_control_array_int(elayer_ctl%igrp_stack_layer_ctl)
      call dealloc_control_array_chara(elayer_ctl%layer_grp_name_ctl)
!
      elayer_ctl%i_dynamic_layers = 0
!
      end subroutine dealloc_ctl_data_ele_layering
!
!   --------------------------------------------------------------------
!
      end module t_ctl_data_ele_layering
