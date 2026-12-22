* 00_master.do - runs every replication do-file in order
* Run it from the folder of the repository (cd there first). Requires Stata 15 or later and the packages installed by
* 00_setup.do. Each step writes its log in logs_stata/ and its estimates in output_stata/.
* Figures are drawn afterwards in R (R/figures.R, R/fig_map.R and R/figures_v3.R).
version 15
clear all
set more off
global ROOT "`c(pwd)'"
foreach d in logs_stata data/derived output_stata paper paper/tables {
    capture mkdir "$ROOT/`d'"
}
* 15_referee.do reads the estimates of 07_extensions.do and 11_sanctioned.do, and 10_honestdid.do reads a file that
* 15_referee.do writes, so these steps run in this order. 16_tables.do runs last.
foreach s in 01_build 02_switchers 03_panel 04_ladder 05_robustness 06_event_study 06b_sun_abraham 07_extensions ///
    08_descriptives 09_es_robustness 11_sanctioned 15_referee 10_honestdid 10b_sign_check 12_attempts 13_sorting ///
    14_magnitude 17_figdata 18_mapdata 19a_eligibility 19b_events 19c_destinations 19d_reconcile 19e_checks ///
    19f_main_followup 16_tables {
    do "$ROOT/stata/run_step.do" `s'
}
