* run_steps.do - runs several replication do-files in order, each with its own log
* usage: do "$ROOT/stata/run_steps.do" 02_switchers 03_panel
foreach s in `0' {
    do "$ROOT/stata/run_step.do" `s'
}
