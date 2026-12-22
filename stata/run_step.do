* run_step.do - runs one replication do-file with its own log in logs_stata/
* usage: do "$ROOT/stata/run_step.do" 01_build
args step
capture log close _all
log using "$ROOT/logs_stata/`step'.log", text replace name(step)
display as text "started " c(current_date) " " c(current_time)
do "$ROOT/stata/`step'.do"
display as text "finished " c(current_date) " " c(current_time)
log close step
