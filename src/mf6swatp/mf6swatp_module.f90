      module mf6swatp_module

!!    MF6SWATp coupling module (Stage A, milestone A1).
!!    Holds the on/off switch for the daily coupling hook and the state it
!!    needs across days. See docs (vault) plan_stageA_revised.md section 6.

      implicit none

      !! activation: MF6 mode is on only if mf6swatp_config_file exists in the
      !! working directory at the time of the first daily hook call. Checked
      !! once (mf6swatp_checked) and cached in mf6swatp_enabled. With no
      !! config file, mf6swatp_enabled stays .false. and the hook is a no-op,
      !! so plain SWAT+ (gwflow=0 or gwflow=1) behaves exactly as unmodified.
      logical :: mf6swatp_enabled = .false.
      logical :: mf6swatp_checked = .false.

      character(len=512) :: mf6swatp_config_file = "mf6swatp.cfg"
      character(len=512) :: mf6swatp_exchange_out_dir = "exchange/out"
      character(len=512) :: mf6swatp_exchange_in_dir  = "exchange/in"

      integer :: mf6swatp_day_index = 0

      !! Same-day coupling (plan_same_day_coupling.md, S1): the API can run a day in two parts, so that MF6 can solve between
      !! them. Part "land" runs the start-of-day work and every object before the first channel or reservoir; part "routing"
      !! runs the rest of the day. The executable and the API's update() use "all", which is the unsplit day.
      integer, parameter :: mf6swatp_part_all = 0
      integer, parameter :: mf6swatp_part_land = 1
      integer, parameter :: mf6swatp_part_routing = 2
      integer :: mf6swatp_part = mf6swatp_part_all
      integer :: mf6swatp_next_object = 0      !! object number at which the routing part resumes (0 = none left)

      !! Feedback path (plan_feedback_path.md, F1): water that MF6 returns to a
      !! channel. Python (through the API) puts a volume per channel in
      !! mf6swatp_gw_to_channel; the channel routine adds it to the channel's
      !! storage the next time it runs (same variable and same place as GWFLOW's
      !! own groundwater exchange), then zeroes the request, so a day that is
      !! not set means zero flow, never a repeat of yesterday. The switch stays
      !! false until the API's first set_value, and the arrays are allocated only
      !! by the library, so an ordinary SWAT+ executable run never touches any of this.
      logical :: mf6swatp_feedback_enabled = .false.

      !! Channel transmission loss (ch_rtmusk.f90): SWAT+ removes `chk x length x width x 24` of water from every channel each day, with
      !! GWFLOW on or off (with GWFLOW on only the reported "seep" is set to zero). When MF6 computes the exchange between channel and
      !! aquifer (Darcy's law with the day's flow depth), this loss must not run as well, or the channel loses the water twice. The
      !! API sets this switch (CONTROL/TRANSLOSS_OFF); it is false in every ordinary run.
      logical :: mf6swatp_transloss_off = .false.
      !! Leakage in the routing (API switch CONTROL/LEAK_IN_ROUTING, false in every ordinary run). By default a removal is
      !! taken from the water the channel holds at the START of the day; with a daily step most channels hold none, so the
      !! removal is lost. With the switch on, a removal is held back in mf6swatp_leak_pending and taken in ch_rtmusk after
      !! the day's inflow has been added to the channel, so it comes out of the water that passes through.
      logical :: mf6swatp_leak_in_routing = .false.
      real(8), allocatable :: mf6swatp_leak_pending(:)             !! m3 still to be removed from the channel today
      !! GWFLOW's channel water in the routing (API switch CONTROL/GWFLOW_TO_ROUTING, false in every ordinary run). As
      !! released, GWFLOW's channel routines change only ch_stor, which ch_rtmusk overwrites from tot_stor, so what they
      !! add or take never reaches the river (swat-model/swatplus issue 360). With the switch on, every such change is
      !! also made to tot_stor (mf6swatp_route_gwflow).
      logical :: mf6swatp_gwflow_to_routing = .false.
      real(8), allocatable, target :: mf6swatp_gwflow_total(:)     !! m3 GWFLOW's channel routines have added (negative: taken) since the start, delivered or not
      real(8), allocatable, target :: mf6swatp_gw_to_channel(:)   !! m3 requested, positive = into the channel
      real(8), allocatable, target :: mf6swatp_gw_applied(:)      !! m3 actually added to (negative: removed from) the channel the last time
      real(8), allocatable, target :: mf6swatp_flood_depth(:)     !! m of water on the floodplain on the last day (0 = no flood); set in sd_channel_sediment3 with GWFLOW's own flood test

      contains

      subroutine mf6swatp_feedback_init(n_channels)

!!    Allocates the two arrays (all zero). Does NOT turn the feedback on: the
!!    API does that at the first set_value, so a run that never sets anything
!!    behaves exactly as without the feedback. A second call keeps the first
!!    allocation.

      implicit none

      integer, intent(in) :: n_channels

      if (.not. allocated(mf6swatp_gw_to_channel)) then
        allocate (mf6swatp_gw_to_channel(n_channels), source = 0.d0)
        allocate (mf6swatp_gw_applied(n_channels), source = 0.d0)
        allocate (mf6swatp_flood_depth(n_channels), source = 0.d0)
        allocate (mf6swatp_leak_pending(n_channels), source = 0.d0)
        allocate (mf6swatp_gwflow_total(n_channels), source = 0.d0)
      end if

      end subroutine mf6swatp_feedback_init

      subroutine mf6swatp_apply_gw_to_channel(ich)

!!    Adds the requested groundwater volume to the water of channel `ich`.
!!    Called from sd_channel_control3 right after GWFLOW's own exchange block
!!    and before the routing.
!!
!!    The water is added to BOTH ch_stor and tot_stor. ch_rtmusk routes the
!!    channel's water from tot_stor (inflow is added to it, the outflow is
!!    taken from it) and then rebuilds ch_stor from it, so a change to ch_stor
!!    alone is overwritten and lost (found by the F3 pulse test, 2026-11-14).
!!    ch_stor is changed too because ch_rtmusk takes the start-of-day storage
!!    for its own water balance from ch_stor and tot_stor = ch_stor + fp_stor
!!    must keep holding; the injected water then counts as water that was
!!    already in the channel at the start of the day.
!!
!!    A removal cannot exceed what the channel holds (the same rule as
!!    gwflow_channel_exch). The amount recorded in mf6swatp_gw_applied is the
!!    change that really happened to the 32-bit storage, so it can be audited.
!!
!!    With mf6swatp_leak_in_routing a removal is not made here: it is stored
!!    in mf6swatp_leak_pending and mf6swatp_take_leak makes it in ch_rtmusk.

      use hydrograph_module, only : ch_stor, tot_stor

      implicit none

      integer, intent(in) :: ich
      real(8) :: wanted
      real :: before

      if (.not. mf6swatp_feedback_enabled) return
      if (ich < 1 .or. ich > size(mf6swatp_gw_to_channel)) return

      wanted = mf6swatp_gw_to_channel(ich)
      mf6swatp_leak_pending(ich) = 0.d0
      if (wanted < 0.d0 .and. mf6swatp_leak_in_routing) then
        mf6swatp_leak_pending(ich) = -wanted
        mf6swatp_gw_applied(ich) = 0.d0            !! mf6swatp_take_leak counts what is really taken
        mf6swatp_gw_to_channel(ich) = 0.d0
        return
      end if
      if (wanted < 0.d0) wanted = max(wanted, -dble(ch_stor(ich)%flo))
      before = ch_stor(ich)%flo
      ch_stor(ich)%flo = before + real(wanted)
      mf6swatp_gw_applied(ich) = dble(ch_stor(ich)%flo) - dble(before)
      tot_stor(ich)%flo = tot_stor(ich)%flo + real(mf6swatp_gw_applied(ich))
      mf6swatp_gw_to_channel(ich) = 0.d0

      end subroutine mf6swatp_apply_gw_to_channel

      subroutine mf6swatp_take_leak(ich, steps_left)

!!    Called by ch_rtmusk in every routing step, after the step's inflow has
!!    been added to tot_stor and before the outflow is computed. Takes an even
!!    share of the pending removal (what one step cannot supply stays pending
!!    for the next); never more than the channel holds at that moment. The water
!!    leaves with its share of everything it carries. If the channel is emptied,
!!    ch_stor and fp_stor are zeroed too, because ch_rtmusk then skips the step
!!    and would otherwise keep yesterday's storage.

      use hydrograph_module, only : ch_stor, fp_stor, tot_stor, hz, operator (*)

      implicit none

      integer, intent(in) :: ich
      integer, intent(in) :: steps_left
      real :: before, take

      if (.not. mf6swatp_feedback_enabled .or. .not. mf6swatp_leak_in_routing) return
      if (ich < 1 .or. ich > size(mf6swatp_leak_pending)) return
      if (mf6swatp_leak_pending(ich) <= 0.d0) return
      before = tot_stor(ich)%flo
      if (before <= 0.) return

      take = real(min(mf6swatp_leak_pending(ich) / dble(max(steps_left, 1)), dble(before)))
      if (before - take < 1.e-6) then
        take = before
        ch_stor(ich) = hz
        fp_stor(ich) = hz
        tot_stor(ich) = hz
      else
        tot_stor(ich) = (1. - take / before) * tot_stor(ich)
        tot_stor(ich)%flo = before - take          !! the water itself exactly (the product above adds rounding)
      end if
      take = before - tot_stor(ich)%flo           !! what really left the 32-bit number
      mf6swatp_gw_applied(ich) = mf6swatp_gw_applied(ich) - dble(take)
      mf6swatp_leak_pending(ich) = max(mf6swatp_leak_pending(ich) - dble(take), 0.d0)

      end subroutine mf6swatp_take_leak

      subroutine mf6swatp_route_gwflow(ich, before)

!!    The change GWFLOW made to the storage of channel `ich` (`before` = ch_stor%flo as it was before the GWFLOW call):
!!    counted in mf6swatp_gwflow_total (library runs only) and, with the API switch on, given to the routing as well.
!!    Water only, as GWFLOW's own change. An ordinary SWAT+ executable run is not touched.

      use hydrograph_module, only : ch_stor, tot_stor

      implicit none

      integer, intent(in) :: ich
      real, intent(in) :: before

      if (allocated(mf6swatp_gwflow_total)) then
        if (ich >= 1 .and. ich <= size(mf6swatp_gwflow_total)) then
          mf6swatp_gwflow_total(ich) = mf6swatp_gwflow_total(ich) + (dble(ch_stor(ich)%flo) - dble(before))
        end if
      end if
      if (.not. mf6swatp_gwflow_to_routing) return
      tot_stor(ich)%flo = max(tot_stor(ich)%flo + (ch_stor(ich)%flo - before), 0.)

      end subroutine mf6swatp_route_gwflow

      subroutine mf6swatp_check_enabled()

!!    Checked once per run, on the first call to mf6swatp_day_exchange.
!!    Sets mf6swatp_enabled from whether mf6swatp_config_file exists in the
!!    working directory. Also refuses to run coupled with GWFLOW active
!!    (bsn_cc%gwflow == 1), since MF6SWATp replaces the lumped aquifers and
!!    running both would double-count groundwater.

      use basin_module, only : bsn_cc

      implicit none

      logical :: file_exists

      if (mf6swatp_checked) return
      mf6swatp_checked = .true.

      inquire (file=trim(mf6swatp_config_file), exist=file_exists)
      mf6swatp_enabled = file_exists

      if (mf6swatp_enabled) then
        write (*,*) "MF6SWATp: enabled (found ", trim(mf6swatp_config_file), ")"
        if (bsn_cc%gwflow == 1) then
          write (*,*) "MF6SWATp: FATAL - ", trim(mf6swatp_config_file), &
            " is present but GWFLOW is active (gwflow = 1)."
          write (*,*) "MF6SWATp: MF6 replaces the lumped aquifers and must run with gwflow = 0."
          write (*,*) "MF6SWATp: remove ", trim(mf6swatp_config_file), &
            " or set gwflow = 0 in codes.bsn, then rerun."
          stop 1
        end if
      end if

      end subroutine mf6swatp_check_enabled

      end module mf6swatp_module
