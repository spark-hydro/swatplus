      module swatplus_bmi

!!    MF6SWATp (S4, proof-of-concept for a SWAT+ API; plan_swatplus_api.md).
!!    The control surface of libswatplus_api.so, following the BMI/XMI
!!    conventions MODFLOW 6 uses, so Python can drive it with xmipy:
!!    every function returns a status (0 = success, 1 = failure) and
!!    get_last_bmi_error gives the message. Compiled only into the library,
!!    never into the swatplus executable (see CMakeLists.txt).
!!
!!    SWAT+ keeps all of its state in module variables, so only one model can
!!    live in a process: initialize works once, and a finalized library
!!    cannot be started again.
!!
!!    update() advances exactly one simulated day. It owns the year/day
!!    counters that the loops in time_control used to own, and calls the same
!!    pieces in the same order: time_control_year_start on the first day of a
!!    year, time_control_day, time_control_year_end after the last.

      use, intrinsic :: iso_c_binding, only : c_int, c_double, c_char, c_null_char, c_ptr, c_loc, c_f_pointer
      use time_module, only : time
      use basin_module, only : prog
      use hru_module, only : sepbtm, hru
      use hydrograph_module, only : sp_ob, sp_ob1, ob, ch_fp_wb
      use sd_channel_module, only : ch_rcurv, rcurv, sd_ch, channel_rating_curve_parameters
      use output_landscape_module, only : hwb_d
      use mf6swatp_module, only : mf6swatp_feedback_enabled, mf6swatp_feedback_init, &
                                  mf6swatp_gw_to_channel, mf6swatp_gw_applied, mf6swatp_transloss_off, &
                                  mf6swatp_flood_depth, mf6swatp_part, mf6swatp_part_all, mf6swatp_part_land, &
                                  mf6swatp_part_routing, mf6swatp_leak_in_routing, mf6swatp_gwflow_to_routing, &
                                  mf6swatp_gwflow_total

      implicit none

      integer, parameter :: LEN_VERSION = 256
      integer, parameter :: LEN_GRIDTYPE = 17
      integer, parameter :: LEN_COMPONENT_NAME = 256
      integer, parameter :: LEN_VAR_ADDRESS = 1024
      integer, parameter :: LEN_VAR_TYPE = 51
      integer, parameter :: LEN_ERR_MESSAGE = 1024

      !! sizes of the character buffers the caller allocates; xmipy reads
      !! these as integer globals by name
      integer(c_int), bind(C, name="BMI_LENVERSION") :: BMI_LENVERSION = LEN_VERSION
      integer(c_int), bind(C, name="BMI_LENGRIDTYPE") :: BMI_LENGRIDTYPE = LEN_GRIDTYPE
      integer(c_int), bind(C, name="BMI_LENCOMPONENTNAME") :: BMI_LENCOMPONENTNAME = LEN_COMPONENT_NAME
      integer(c_int), bind(C, name="BMI_LENVARADDRESS") :: BMI_LENVARADDRESS = LEN_VAR_ADDRESS
      integer(c_int), bind(C, name="BMI_LENVARTYPE") :: BMI_LENVARTYPE = LEN_VAR_TYPE
      integer(c_int), bind(C, name="BMI_LENERRMESSAGE") :: BMI_LENERRMESSAGE = LEN_ERR_MESSAGE

      integer(c_int), parameter :: BMI_SUCCESS = 0
      integer(c_int), parameter :: BMI_FAILURE = 1

      logical, save, private :: api_initialized = .false.
      logical, save, private :: api_ever_initialized = .false.
      logical, save, private :: api_year_open = .false.
      logical, save, private :: api_mid_day = .false.      !! the land part of a day has run, the routing part has not
      logical, save, private :: api_order_checked = .false.
      integer, save, private :: api_curyr = 0            !! sequential year being run
      integer, save, private :: api_julian_day = 0       !! day of year last run
      integer, save, private :: api_day_last = 0         !! last day of the open year
      integer, save, private :: api_days_done = 0        !! days run so far
      integer, save, private :: api_days_total = 0       !! days in the whole run
      character(len=LEN_ERR_MESSAGE), save, private :: api_last_error = ""

      !! variables readable through get_value_ptr (S5). The name lookup is
      !! var_code(); adding a variable means one new code, one case in
      !! var_code, and one case each in get_var_type / get_var_shape /
      !! get_value_ptr.
      integer, parameter, private :: VAR_NONE = 0
      integer, parameter, private :: VAR_SEPBTM = 1     !! HRU/SEPBTM  (float, one value per HRU)
      integer, parameter, private :: VAR_AREA_HA = 2    !! HRU/AREA_HA (double, copy made at initialize)
      integer, parameter, private :: VAR_GW_IN = 3       !! CHANNEL/GW_FLOW_IN (double, m3 per channel, settable): water MF6 returns to the channel
      integer, parameter, private :: VAR_GW_APPLIED = 4   !! CHANNEL/GW_APPLIED (double, m3 per channel, read only): what SWAT+ really added
      integer, parameter, private :: VAR_CH_OUTFLOW = 5   !! CHANNEL/OUTFLOW (double, m3/day, read only): water leaving each channel on the last day
      integer, parameter, private :: VAR_CH_LOSSES = 6    !! CHANNEL/LOSSES (double, m3/day, read only): transmission loss + evaporation on the last day
      integer, parameter, private :: VAR_CH_STORED = 7    !! CHANNEL/STORED (double, m3, read only): water held in channel + floodplain + wetland at the end of the last day
      integer, parameter, private :: VAR_CH_DEPTH = 8     !! CHANNEL/FLOW_DEPTH (double, m, read only): depth of water on the rating curve at the last day's outflow rate (ch_rcurv%out2%dep)
      integer, parameter, private :: VAR_CH_CHSTOR = 12   !! CHANNEL/CH_STORED (double, m3, read only): water held in the channel itself at the end of the last day (ch_fp_wb%ch_stor); the part the feedback removes water from
      integer, parameter, private :: VAR_ETREM = 13    !! HRU/ET_REMAINING (double, mm, read only): potential ET minus actual ET of the last day, hwb_d%pet - hwb_d%et; the same number GWFLOW calls etremain (hru_control.f90: pet_day - etday), which exists only when GWFLOW is on
      integer, parameter, private :: VAR_FLAG_TL = 10    !! CONTROL/TRANSLOSS_OFF (integer, 1 value, settable): 1 = SWAT+ skips its channel transmission loss
      integer, parameter, private :: VAR_CH_TLOSS = 11   !! CHANNEL/TRANSMISSION_LOSS (double, m3/day, read only): SWAT+'s own loss on the last day (ch_fp_wb%tl)
      integer, parameter, private :: VAR_CH_FLOOD = 14   !! CHANNEL/FLOOD_DEPTH (double, m, read only): depth of water over the floodplain on the last day, at the day's peak flow; 0 on a day without flood (same test as GWFLOW's floodplain exchange: peak flow > 1.5 x the flow at bankfull)
      integer, parameter, private :: VAR_CH_WETPER = 9    !! CHANNEL/WETTED_PERIMETER (double, m, read only): wetted perimeter at that depth (ch_rcurv%out2%wet_perim)
      integer, parameter, private :: VAR_FLAG_DEPTH = 15  !! CONTROL/DEPTH_FROM_FLOW (integer, 1 value, settable): 1 = FLOW_DEPTH and WETTED_PERIMETER come from the water that passed on the last day (outflow plus what MF6 removed), not from the outflow of channels that still hold water
      integer, parameter, private :: VAR_FLAG_LEAK = 16   !! CONTROL/LEAK_IN_ROUTING (integer, 1 value, settable): 1 = a removal asked through CHANNEL/GW_FLOW_IN is taken during the routing, after the day's inflow, instead of from the storage at the start of the day
      integer, parameter, private :: VAR_CH_WIDTH = 17    !! CHANNEL/WIDTH (double, m, read only): channel top width at bankfull (sd_ch%chw, after calibration.cal)
      integer, parameter, private :: VAR_CH_BKDEPTH = 18  !! CHANNEL/BANKFULL_DEPTH (double, m, read only): channel depth (sd_ch%chd, after calibration.cal)
      integer, parameter, private :: VAR_CH_BKPERIM = 19  !! CHANNEL/BANKFULL_PERIMETER (double, m, read only): wetted perimeter at bankfull on SWAT+'s rating curve (made at start-up, before calibration.cal)
      integer, parameter, private :: VAR_FLAG_GWR = 20    !! CONTROL/GWFLOW_TO_ROUTING (integer, 1 value, settable): 1 = what GWFLOW's channel routines add to or take from a channel also reaches the routed water (as released it changes only ch_stor, which the routing overwrites)
      integer, parameter, private :: VAR_CH_GWTOTAL = 21 !! CHANNEL/GWFLOW_TOTAL (double, m3, read only): what GWFLOW's channel routines have added to (negative: taken from) each channel since the start, whether the routing received it or not

      !! hru(j)%area_ha as a flat double-precision array: area_ha is a
      !! component of an array of derived types, so it has no flat memory of
      !! its own to point at
      real(c_double), allocatable, target, save, private :: api_area_ha(:), api_etrem(:)

      !! per-channel daily water balance terms, copied from ch_fp_wb after every
      !! update (the feedback test, F3, needs them: for a channel that receives
      !! a volume, outflow + losses + the change in stored water must account
      !! for all of it)
      real(c_double), allocatable, target, save, private :: api_ch_outflow(:), api_ch_losses(:), api_ch_stored(:)
      real(c_double), allocatable, target, save, private :: api_ch_depth(:), api_ch_wetper(:), api_ch_tloss(:), api_ch_chstor(:)
      integer(c_int), target, save, private :: api_transloss_flag(1) = 0
      integer(c_int), target, save, private :: api_depth_flag(1) = 0, api_leak_flag(1) = 0, api_gwr_flag(1) = 0
      real(c_double), allocatable, target, save, private :: api_ch_width(:), api_ch_bkdepth(:), api_ch_bkperim(:)

      contains

      function bmi_initialize(config_file) result(bmi_status) bind(C, name="initialize")
        character(kind=c_char), intent(in) :: config_file(*)
        integer(c_int) :: bmi_status
        external :: swat_initialize, time_control_start
        integer :: j

        bmi_status = BMI_FAILURE
        if (api_ever_initialized) then
          call set_error("SWAT+ was already initialized in this process; it keeps its state in module variables and cannot be started twice")
          return
        end if
        api_ever_initialized = .true.

        call swat_initialize

        if (time%step < 0) then
          call set_error("export-coefficient mode (time%step < 0) is not supported by the API")
          return
        end if

        call time_control_start
        api_days_total = count_run_days()
        api_curyr = 0
        api_julian_day = 0
        api_days_done = 0
        api_year_open = .false.

        allocate (api_area_ha(sp_ob%hru), api_etrem(sp_ob%hru), source = 0.0_c_double)
        do j = 1, sp_ob%hru
          api_area_ha(j) = real(hru(j)%area_ha, c_double)
        end do

        call mf6swatp_feedback_init (sp_ob%chandeg)     !! allocates only; the feedback is switched on by the first set_value
        allocate (api_ch_outflow(sp_ob%chandeg), api_ch_losses(sp_ob%chandeg), api_ch_stored(sp_ob%chandeg), source = 0.0_c_double)
        allocate (api_ch_depth(sp_ob%chandeg), api_ch_wetper(sp_ob%chandeg), api_ch_tloss(sp_ob%chandeg), api_ch_chstor(sp_ob%chandeg), source = 0.0_c_double)

        allocate (api_ch_width(sp_ob%chandeg), api_ch_bkdepth(sp_ob%chandeg), api_ch_bkperim(sp_ob%chandeg), source = 0.0_c_double)
        call fill_channel_geometry

        api_initialized = .true.
        bmi_status = BMI_SUCCESS
      end function bmi_initialize

      function bmi_update() result(bmi_status) bind(C, name="update")
        integer(c_int) :: bmi_status
        external :: time_control_day

        bmi_status = BMI_FAILURE
        if (.not. day_can_start("update")) return
        if (.not. start_next_day()) return

        mf6swatp_part = mf6swatp_part_all
        call time_control_day (api_julian_day)
        call finish_day

        call fill_hru_outputs
        call fill_channel_outputs
        bmi_status = BMI_SUCCESS
      end function bmi_update

      !! MF6SWATp same-day coupling: the first part of a day (start-of-day work, land objects). HRU outputs
      !! (HRU/SEPBTM, HRU/ET_REMAINING) are today's after this call; channel outputs are still yesterday's.
      function bmi_update_land() result(bmi_status) bind(C, name="mf6swatp_update_land")
        integer(c_int) :: bmi_status
        external :: time_control_day

        bmi_status = BMI_FAILURE
        if (.not. day_can_start("mf6swatp_update_land")) return
        if (.not. api_order_checked) then
          if (.not. land_before_routing()) then
            call set_error("this model runs a land object after a channel or reservoir; the day cannot be split")
            return
          end if
          api_order_checked = .true.
        end if
        if (.not. start_next_day()) return

        mf6swatp_part = mf6swatp_part_land
        call time_control_day (api_julian_day)
        mf6swatp_part = mf6swatp_part_all
        api_mid_day = .true.

        call fill_hru_outputs
        bmi_status = BMI_SUCCESS
      end function bmi_update_land

      !! The second part of the day started by mf6swatp_update_land: channels, reservoirs, end of day.
      !! CHANNEL/GW_FLOW_IN set between the two calls is applied on this same day.
      function bmi_update_routing() result(bmi_status) bind(C, name="mf6swatp_update_routing")
        integer(c_int) :: bmi_status
        external :: time_control_day

        bmi_status = BMI_FAILURE
        if (.not. api_initialized .or. .not. api_mid_day) then
          call set_error("mf6swatp_update_routing must follow mf6swatp_update_land")
          return
        end if

        mf6swatp_part = mf6swatp_part_routing
        call time_control_day (api_julian_day)
        mf6swatp_part = mf6swatp_part_all
        api_mid_day = .false.
        call finish_day

        call fill_channel_outputs
        bmi_status = BMI_SUCCESS
      end function bmi_update_routing

      logical function day_can_start(caller)
        character(len=*), intent(in) :: caller

        day_can_start = .false.
        if (.not. api_initialized) then
          call set_error(caller // " called before initialize, or after finalize")
          return
        end if
        if (api_mid_day) then
          call set_error(caller // " called in the middle of a day: call mf6swatp_update_routing first")
          return
        end if
        if (api_days_done >= api_days_total) then
          call set_error("the run is already at its end time")
          return
        end if
        day_can_start = .true.
      end function day_can_start

      !! opens the next year if needed and moves to the next day
      logical function start_next_day()
        external :: time_control_year_start

        start_next_day = .false.
        if (.not. api_year_open) then
          api_curyr = api_curyr + 1
          call time_control_year_start (api_curyr)
          api_julian_day = time%day_start - 1
          api_day_last = time%day_end_yr
          if (api_day_last <= api_julian_day) then
            call set_error("the year to run contains no days")
            return
          end if
          api_year_open = .true.
        end if
        api_julian_day = api_julian_day + 1
        start_next_day = .true.
      end function start_next_day

      subroutine finish_day()
        external :: time_control_year_end

        api_days_done = api_days_done + 1
        if (api_julian_day == api_day_last) then
          call time_control_year_end
          api_year_open = .false.
        end if
      end subroutine finish_day

      !! true if no HRU, landscape unit or gwflow object comes after the first channel or reservoir in the run order
      logical function land_before_routing()
        integer :: i
        logical :: routing

        land_before_routing = .true.
        routing = .false.
        i = sp_ob1%objs
        do while (i /= 0)
          if (ob(i)%typ == "chandeg" .or. ob(i)%typ == "res") routing = .true.
          if (routing .and. (ob(i)%typ == "hru" .or. ob(i)%typ == "ru" .or. ob(i)%typ == "hru_lte" .or.   &
                             ob(i)%typ == "gwflow")) then
            land_before_routing = .false.
            return
          end if
          i = ob(i)%cmd_next
        end do
      end function land_before_routing

      subroutine fill_hru_outputs()
        integer :: j

        do j = 1, size(api_etrem)
          api_etrem(j) = real(hwb_d(j)%pet, c_double) - real(hwb_d(j)%et, c_double)
        end do
      end subroutine fill_hru_outputs

      subroutine fill_channel_outputs()
        integer :: j

        do j = 1, size(api_ch_outflow)
          api_ch_outflow(j) = real(ch_fp_wb(j)%outflo, c_double)
          api_ch_losses(j) = real(ch_fp_wb(j)%tl, c_double) + real(ch_fp_wb(j)%ev, c_double)
          api_ch_stored(j) = real(ch_fp_wb(j)%tot_stor, c_double) + real(ch_fp_wb(j)%wet_stor, c_double)
          if (api_depth_flag(1) /= 0) then
            call depth_from_flow(j)
          !! SWAT+ does not reset the rating curve of a channel that holds no water (ch_rtmusk skips it), so out2 keeps an old
          !! value: report depth and wetted perimeter only for channels that hold water (same limit as ch_rtmusk, 1e-6 m3)
          else if (ch_fp_wb(j)%tot_stor > 1.0e-6) then
            api_ch_depth(j) = real(ch_rcurv(j)%out2%dep, c_double)
            api_ch_wetper(j) = real(ch_rcurv(j)%out2%wet_perim, c_double)
          else
            api_ch_depth(j) = 0.0_c_double
            api_ch_wetper(j) = 0.0_c_double
          end if
          api_ch_tloss(j) = real(ch_fp_wb(j)%tl, c_double)
          api_ch_chstor(j) = real(ch_fp_wb(j)%ch_stor, c_double)
        end do
        call fill_channel_geometry
      end subroutine fill_channel_outputs

      !! depth and wetted perimeter on the rating curve at the rate of the water that passed through channel j on the last
      !! day: its outflow plus what was removed for MF6 (otherwise a channel that loses all its water would look dry the next
      !! day and flip between wet and dry). 0 when no water passed. SWAT+'s scratch curve `rcurv` is put back afterwards.
      subroutine depth_from_flow(j)
        integer, intent(in) :: j
        external :: rcurv_interp_flo
        type (channel_rating_curve_parameters) :: kept
        real :: passed

        passed = ch_fp_wb(j)%outflo
        if (allocated(mf6swatp_gw_applied)) passed = passed + real(max(-mf6swatp_gw_applied(j), 0.d0))
        if (passed > 1.0e-6) then
          kept = rcurv
          call rcurv_interp_flo (j, passed / 86400.)
          api_ch_depth(j) = real(rcurv%dep, c_double)
          api_ch_wetper(j) = real(rcurv%wet_perim, c_double)
          rcurv = kept
        else
          api_ch_depth(j) = 0.0_c_double
          api_ch_wetper(j) = 0.0_c_double
        end if
      end subroutine depth_from_flow

      subroutine fill_channel_geometry()
        integer :: j

        do j = 1, size(api_ch_width)
          api_ch_width(j) = real(sd_ch(j)%chw, c_double)
          api_ch_bkdepth(j) = real(sd_ch(j)%chd, c_double)
          api_ch_bkperim(j) = real(ch_rcurv(j)%elev(2)%wet_perim, c_double)
        end do
      end subroutine fill_channel_geometry

      function bmi_finalize() result(bmi_status) bind(C, name="finalize")
        integer(c_int) :: bmi_status
        external :: time_control_finish, swat_finish

        bmi_status = BMI_FAILURE
        if (.not. api_initialized) then
          call set_error("finalize called before initialize, or twice")
          return
        end if
        if (api_mid_day) then
          call set_error("finalize called in the middle of a day: call mf6swatp_update_routing first")
          return
        end if
        call time_control_finish
        call swat_finish
        api_initialized = .false.
        bmi_status = BMI_SUCCESS
      end function bmi_finalize

      function bmi_get_start_time(start_time) result(bmi_status) bind(C, name="get_start_time")
        real(c_double), intent(out) :: start_time
        integer(c_int) :: bmi_status
        start_time = 0.0_c_double
        bmi_status = BMI_SUCCESS
      end function bmi_get_start_time

      function bmi_get_end_time(end_time) result(bmi_status) bind(C, name="get_end_time")
        real(c_double), intent(out) :: end_time
        integer(c_int) :: bmi_status
        end_time = 0.0_c_double
        if (.not. api_initialized) then
          call set_error("get_end_time called before initialize")
          bmi_status = BMI_FAILURE
          return
        end if
        end_time = real(api_days_total, c_double)
        bmi_status = BMI_SUCCESS
      end function bmi_get_end_time

      function bmi_get_current_time(current_time) result(bmi_status) bind(C, name="get_current_time")
        real(c_double), intent(out) :: current_time
        integer(c_int) :: bmi_status
        current_time = real(api_days_done, c_double)
        bmi_status = BMI_SUCCESS
      end function bmi_get_current_time

      function bmi_get_time_step(time_step) result(bmi_status) bind(C, name="get_time_step")
        real(c_double), intent(out) :: time_step
        integer(c_int) :: bmi_status
        time_step = 1.0_c_double
        bmi_status = BMI_SUCCESS
      end function bmi_get_time_step

      function bmi_get_component_name(name) result(bmi_status) bind(C, name="get_component_name")
        character(kind=c_char), intent(out) :: name(*)
        integer(c_int) :: bmi_status
        call to_c_string("SWATPLUS", name, LEN_COMPONENT_NAME)
        bmi_status = BMI_SUCCESS
      end function bmi_get_component_name

      function bmi_get_version(version) result(bmi_status) bind(C, name="get_version")
        character(kind=c_char), intent(out) :: version(*)
        integer(c_int) :: bmi_status
        if (api_ever_initialized) then
          call to_c_string(trim(adjustl(prog)), version, LEN_VERSION)
        else
          call to_c_string("SWAT+ (not initialized)", version, LEN_VERSION)
        end if
        bmi_status = BMI_SUCCESS
      end function bmi_get_version

      function bmi_get_last_error(bmi_error) result(bmi_status) bind(C, name="get_last_bmi_error")
        character(kind=c_char), intent(out) :: bmi_error(*)
        integer(c_int) :: bmi_status
        call to_c_string(api_last_error, bmi_error, LEN_ERR_MESSAGE)
        bmi_status = BMI_SUCCESS
      end function bmi_get_last_error

      !! ---- variable access (S5) ---------------------------------------------

      function bmi_get_var_rank(c_var_address, var_rank) result(bmi_status) bind(C, name="get_var_rank")
        character(kind=c_char), intent(in) :: c_var_address(*)
        integer(c_int), intent(out) :: var_rank
        integer(c_int) :: bmi_status

        var_rank = 0
        bmi_status = BMI_FAILURE
        if (var_code(c_var_address) == VAR_NONE) return
        var_rank = 1          !! both variables are 1-D, one value per HRU
        bmi_status = BMI_SUCCESS
      end function bmi_get_var_rank

      function bmi_get_var_type(c_var_address, var_type) result(bmi_status) bind(C, name="get_var_type")
        character(kind=c_char), intent(in) :: c_var_address(*)
        character(kind=c_char), intent(out) :: var_type(*)
        integer(c_int) :: bmi_status

        bmi_status = BMI_FAILURE
        select case (var_code(c_var_address))
        case (VAR_SEPBTM)
          call to_c_string("FLOAT", var_type, LEN_VAR_TYPE)
        case (VAR_FLAG_TL, VAR_FLAG_DEPTH, VAR_FLAG_LEAK, VAR_FLAG_GWR)
          call to_c_string("INTEGER", var_type, LEN_VAR_TYPE)
        case (VAR_CH_GWTOTAL, VAR_AREA_HA, VAR_ETREM, VAR_GW_IN, VAR_GW_APPLIED, VAR_CH_OUTFLOW, VAR_CH_LOSSES, VAR_CH_STORED, VAR_CH_DEPTH, VAR_CH_WETPER, VAR_CH_TLOSS, VAR_CH_CHSTOR, VAR_CH_FLOOD, VAR_CH_WIDTH, VAR_CH_BKDEPTH, VAR_CH_BKPERIM)
          call to_c_string("DOUBLE", var_type, LEN_VAR_TYPE)
        case default
          return
        end select
        bmi_status = BMI_SUCCESS
      end function bmi_get_var_type

      function bmi_get_var_shape(c_var_address, var_shape) result(bmi_status) bind(C, name="get_var_shape")
        character(kind=c_char), intent(in) :: c_var_address(*)
        integer(c_int), intent(out) :: var_shape(*)
        integer(c_int) :: bmi_status

        bmi_status = BMI_FAILURE
        select case (var_code(c_var_address))
        case (VAR_SEPBTM)
          var_shape(1) = size(sepbtm)
        case (VAR_AREA_HA)
          var_shape(1) = size(api_area_ha)
        case (VAR_ETREM)
          var_shape(1) = size(api_etrem)
        case (VAR_GW_IN)
          var_shape(1) = size(mf6swatp_gw_to_channel)
        case (VAR_GW_APPLIED)
          var_shape(1) = size(mf6swatp_gw_applied)
        case (VAR_CH_GWTOTAL)
          var_shape(1) = size(mf6swatp_gwflow_total)
        case (VAR_CH_OUTFLOW)
          var_shape(1) = size(api_ch_outflow)
        case (VAR_CH_LOSSES)
          var_shape(1) = size(api_ch_losses)
        case (VAR_CH_STORED)
          var_shape(1) = size(api_ch_stored)
        case (VAR_CH_DEPTH)
          var_shape(1) = size(api_ch_depth)
        case (VAR_CH_WETPER)
          var_shape(1) = size(api_ch_wetper)
        case (VAR_CH_TLOSS)
          var_shape(1) = size(api_ch_tloss)
        case (VAR_CH_CHSTOR)
          var_shape(1) = size(api_ch_chstor)
        case (VAR_CH_FLOOD)
          var_shape(1) = size(mf6swatp_flood_depth)
        case (VAR_FLAG_TL, VAR_FLAG_DEPTH, VAR_FLAG_LEAK, VAR_FLAG_GWR)
          var_shape(1) = 1
        case (VAR_CH_WIDTH, VAR_CH_BKDEPTH, VAR_CH_BKPERIM)
          var_shape(1) = size(api_ch_width)
        case default
          return
        end select
        bmi_status = BMI_SUCCESS
      end function bmi_get_var_shape

      !! hands out the address of SWAT+'s own memory; nothing is copied, so
      !! the caller sees every later update. The address stays valid until
      !! finalize (sepbtm is allocated once, in allocate_parms)
      function bmi_get_value_ptr(c_var_address, x) result(bmi_status) bind(C, name="get_value_ptr")
        character(kind=c_char), intent(in) :: c_var_address(*)
        type(c_ptr), intent(out) :: x
        integer(c_int) :: bmi_status

        bmi_status = BMI_FAILURE
        select case (var_code(c_var_address))
        case (VAR_SEPBTM)
          x = c_loc(sepbtm(1))
        case (VAR_AREA_HA)
          x = c_loc(api_area_ha(1))
        case (VAR_ETREM)
          x = c_loc(api_etrem(1))
        case (VAR_GW_IN)
          if (size(mf6swatp_gw_to_channel) == 0) then
            call set_error("this model has no swat-deg (chandeg) channels")
            return
          end if
          x = c_loc(mf6swatp_gw_to_channel(1))
        case (VAR_GW_APPLIED)
          if (size(mf6swatp_gw_applied) == 0) then
            call set_error("this model has no swat-deg (chandeg) channels")
            return
          end if
          x = c_loc(mf6swatp_gw_applied(1))
        case (VAR_CH_GWTOTAL)
          if (size(mf6swatp_gwflow_total) == 0) then
            call set_error("this model has no swat-deg (chandeg) channels")
            return
          end if
          x = c_loc(mf6swatp_gwflow_total(1))
        case (VAR_CH_FLOOD)
          if (size(mf6swatp_flood_depth) == 0) then
            call set_error("this model has no swat-deg (chandeg) channels")
            return
          end if
          x = c_loc(mf6swatp_flood_depth(1))
        case (VAR_FLAG_TL)
          x = c_loc(api_transloss_flag(1))
        case (VAR_FLAG_DEPTH)
          x = c_loc(api_depth_flag(1))
        case (VAR_FLAG_LEAK)
          x = c_loc(api_leak_flag(1))
        case (VAR_FLAG_GWR)
          x = c_loc(api_gwr_flag(1))
        case (VAR_CH_WIDTH, VAR_CH_BKDEPTH, VAR_CH_BKPERIM)
          if (size(api_ch_width) == 0) then
            call set_error("this model has no swat-deg (chandeg) channels")
            return
          end if
          if (var_code(c_var_address) == VAR_CH_WIDTH) x = c_loc(api_ch_width(1))
          if (var_code(c_var_address) == VAR_CH_BKDEPTH) x = c_loc(api_ch_bkdepth(1))
          if (var_code(c_var_address) == VAR_CH_BKPERIM) x = c_loc(api_ch_bkperim(1))
        case (VAR_CH_OUTFLOW, VAR_CH_LOSSES, VAR_CH_STORED, VAR_CH_DEPTH, VAR_CH_WETPER, VAR_CH_TLOSS, VAR_CH_CHSTOR)
          if (size(api_ch_outflow) == 0) then
            call set_error("this model has no swat-deg (chandeg) channels")
            return
          end if
          if (var_code(c_var_address) == VAR_CH_OUTFLOW) x = c_loc(api_ch_outflow(1))
          if (var_code(c_var_address) == VAR_CH_LOSSES) x = c_loc(api_ch_losses(1))
          if (var_code(c_var_address) == VAR_CH_STORED) x = c_loc(api_ch_stored(1))
          if (var_code(c_var_address) == VAR_CH_DEPTH) x = c_loc(api_ch_depth(1))
          if (var_code(c_var_address) == VAR_CH_WETPER) x = c_loc(api_ch_wetper(1))
          if (var_code(c_var_address) == VAR_CH_TLOSS) x = c_loc(api_ch_tloss(1))
          if (var_code(c_var_address) == VAR_CH_CHSTOR) x = c_loc(api_ch_chstor(1))
        case default
          return
        end select
        bmi_status = BMI_SUCCESS
      end function bmi_get_value_ptr

      !! copies the caller's array into SWAT+'s request array. The caller must
      !! pass exactly get_var_shape values: nothing here can check the length of
      !! a bare pointer. Only CHANNEL/GW_FLOW_IN and the CONTROL switches can be set;
      !! the first GW_FLOW_IN switches the feedback on.
      function bmi_set_value(c_var_address, c_arr_ptr) result(bmi_status) bind(C, name="set_value")
        character(kind=c_char), intent(in) :: c_var_address(*)
        type(c_ptr), intent(in) :: c_arr_ptr
        integer(c_int) :: bmi_status
        real(c_double), pointer :: values(:)
        integer(c_int), pointer :: ivalues(:)

        bmi_status = BMI_FAILURE
        select case (var_code(c_var_address))
        case (VAR_FLAG_TL)
          call c_f_pointer(c_arr_ptr, ivalues, [1])
          api_transloss_flag(1) = ivalues(1)
          mf6swatp_transloss_off = (ivalues(1) /= 0)
        case (VAR_FLAG_DEPTH)
          call c_f_pointer(c_arr_ptr, ivalues, [1])
          api_depth_flag(1) = ivalues(1)
        case (VAR_FLAG_LEAK)
          call c_f_pointer(c_arr_ptr, ivalues, [1])
          api_leak_flag(1) = ivalues(1)
          mf6swatp_leak_in_routing = (ivalues(1) /= 0)
        case (VAR_FLAG_GWR)
          call c_f_pointer(c_arr_ptr, ivalues, [1])
          api_gwr_flag(1) = ivalues(1)
          mf6swatp_gwflow_to_routing = (ivalues(1) /= 0)
        case (VAR_GW_IN)
          if (size(mf6swatp_gw_to_channel) == 0) then
            call set_error("this model has no swat-deg (chandeg) channels")
            return
          end if
          call c_f_pointer(c_arr_ptr, values, [size(mf6swatp_gw_to_channel)])
          mf6swatp_gw_to_channel = values
          mf6swatp_feedback_enabled = .true.
        case (VAR_CH_GWTOTAL, VAR_SEPBTM, VAR_AREA_HA, VAR_ETREM, VAR_GW_APPLIED, VAR_CH_OUTFLOW, VAR_CH_LOSSES, VAR_CH_STORED, VAR_CH_DEPTH, VAR_CH_WETPER, VAR_CH_TLOSS, VAR_CH_CHSTOR, VAR_CH_FLOOD, VAR_CH_WIDTH, VAR_CH_BKDEPTH, VAR_CH_BKPERIM)
          call set_error("this variable is read only; only CHANNEL/GW_FLOW_IN and the CONTROL switches can be set")
          return
        case default
          return
        end select
        bmi_status = BMI_SUCCESS
      end function bmi_set_value

      !! which variable a C address names (upper-cased, so "hru/sepbtm"
      !! works too). Sets the error message and returns VAR_NONE when the
      !! library is not running or the name is unknown.
      function var_code(c_var_address) result(code)
        character(kind=c_char), intent(in) :: c_var_address(*)
        integer :: code
        character(len=LEN_VAR_ADDRESS) :: name
        integer :: i, ch

        code = VAR_NONE
        if (.not. api_initialized) then
          call set_error("variables can only be read between initialize and finalize")
          return
        end if

        name = ""
        do i = 1, LEN_VAR_ADDRESS - 1
          if (c_var_address(i) == c_null_char) exit
          ch = iachar(c_var_address(i))
          if (ch >= iachar("a") .and. ch <= iachar("z")) ch = ch - 32
          name(i:i) = achar(ch)
        end do

        select case (trim(name))
        case ("HRU/SEPBTM")
          code = VAR_SEPBTM
        case ("HRU/AREA_HA")
          code = VAR_AREA_HA
        case ("HRU/ET_REMAINING")
          code = VAR_ETREM
        case ("CHANNEL/GW_FLOW_IN")
          code = VAR_GW_IN
        case ("CHANNEL/GW_APPLIED")
          code = VAR_GW_APPLIED
        case ("CHANNEL/OUTFLOW")
          code = VAR_CH_OUTFLOW
        case ("CHANNEL/LOSSES")
          code = VAR_CH_LOSSES
        case ("CHANNEL/STORED")
          code = VAR_CH_STORED
        case ("CHANNEL/FLOW_DEPTH")
          code = VAR_CH_DEPTH
        case ("CONTROL/TRANSLOSS_OFF")
          code = VAR_FLAG_TL
        case ("CHANNEL/TRANSMISSION_LOSS")
          code = VAR_CH_TLOSS
        case ("CHANNEL/CH_STORED")
          code = VAR_CH_CHSTOR
        case ("CHANNEL/FLOOD_DEPTH")
          code = VAR_CH_FLOOD
        case ("CHANNEL/WETTED_PERIMETER")
          code = VAR_CH_WETPER
        case ("CONTROL/DEPTH_FROM_FLOW")
          code = VAR_FLAG_DEPTH
        case ("CONTROL/LEAK_IN_ROUTING")
          code = VAR_FLAG_LEAK
        case ("CHANNEL/GWFLOW_TOTAL")
          code = VAR_CH_GWTOTAL
        case ("CONTROL/GWFLOW_TO_ROUTING")
          code = VAR_FLAG_GWR
        case ("CHANNEL/WIDTH")
          code = VAR_CH_WIDTH
        case ("CHANNEL/BANKFULL_DEPTH")
          code = VAR_CH_BKDEPTH
        case ("CHANNEL/BANKFULL_PERIMETER")
          code = VAR_CH_BKPERIM
        case default
          call set_error("unknown variable '" // trim(name) // "'; available: HRU/SEPBTM, HRU/AREA_HA, HRU/ET_REMAINING, CHANNEL/GW_FLOW_IN, CHANNEL/GW_APPLIED, CHANNEL/GWFLOW_TOTAL, CHANNEL/OUTFLOW, CHANNEL/LOSSES, CHANNEL/STORED, CHANNEL/FLOW_DEPTH, CHANNEL/WETTED_PERIMETER, CHANNEL/TRANSMISSION_LOSS, CHANNEL/CH_STORED, CHANNEL/FLOOD_DEPTH, CHANNEL/WIDTH, CHANNEL/BANKFULL_DEPTH, CHANNEL/BANKFULL_PERIMETER, CONTROL/TRANSLOSS_OFF, CONTROL/DEPTH_FROM_FLOW, CONTROL/LEAK_IN_ROUTING, CONTROL/GWFLOW_TO_ROUTING")
        end select
      end function var_code

      !! number of days the run will simulate, from the same rules
      !! time_control_year_start applies (leap years, first and last day)
      function count_run_days() result(total)
        integer :: total
        integer :: iy, yr, days_in_year, first, last

        total = 0
        do iy = 1, time%nbyr
          yr = time%yrc_start + iy - 1
          days_in_year = 365
          if (mod(yr, 4) == 0) then
            if (mod(yr, 100) /= 0 .or. mod(yr, 400) == 0) days_in_year = 366
          end if
          first = 1
          if (iy == 1) first = max(time%day_start, 1)
          last = days_in_year
          if (iy == time%nbyr .and. time%day_end > 0) last = min(time%day_end, days_in_year)
          total = total + max(last - first + 1, 0)
        end do
      end function count_run_days

      subroutine set_error(message)
        character(len=*), intent(in) :: message
        api_last_error = message
      end subroutine set_error

      subroutine to_c_string(text, buffer, buffer_length)
        character(len=*), intent(in) :: text
        character(kind=c_char), intent(out) :: buffer(*)
        integer, intent(in) :: buffer_length
        integer :: n, i

        n = min(len_trim(text), buffer_length - 1)
        do i = 1, n
          buffer(i) = text(i:i)
        end do
        buffer(n + 1) = c_null_char
      end subroutine to_c_string

      end module swatplus_bmi
