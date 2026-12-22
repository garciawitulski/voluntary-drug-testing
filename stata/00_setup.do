* 00_setup.do - installs the user-written packages used by the replication files
version 15
clear all
set more off
* Run it from the folder of the repository (cd there first).
global ROOT "`c(pwd)'"
capture mkdir "$ROOT/logs_stata"
capture log close _all
log using "$ROOT/logs_stata/00_setup.log", text replace name(setup)
foreach p in ftools reghdfe did_multiplegt_dyn eventstudyinteract avar estout gtools {
    capture noisily ssc install `p', replace
    display as text "`p' rc=" _rc
}
capture noisily ftools, compile
capture noisily reghdfe, compile
capture noisily net install honestdid, from("https://raw.githubusercontent.com/mcaceresb/stata-honestdid/main") replace
display as text "honestdid rc=" _rc
which reghdfe
which did_multiplegt_dyn
which eventstudyinteract
which honestdid
which avar
about
log close setup
