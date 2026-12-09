# Non-project Vivado flow: Verilog + XDC -> bitstream.
#   vivado -mode batch -source build.tcl -tclargs <top.v> <constraints.xdc> <outdir> [<more.v ...>]

lassign $argv verilog xdc outdir extra
set part xc7a100tcsg324-1

file mkdir $outdir

read_verilog $verilog
foreach v $extra { read_verilog $v }
read_xdc $xdc

synth_design -top top -part $part
report_utilization -file $outdir/utilization_synth.rpt

opt_design
place_design
route_design

report_utilization -file $outdir/utilization.rpt
report_timing_summary -file $outdir/timing.rpt
report_drc -file $outdir/drc.rpt

# Fail the build if timing isn't met: a bitstream that misses timing may still
# appear to work on the bench, which is worse than not building at all.
set wns [get_property SLACK [get_timing_paths -max_paths 1 -nworst 1 -setup]]
puts "Worst negative slack: $wns ns"
if {$wns < 0} {
  error "Timing not met (WNS = $wns ns); see $outdir/timing.rpt"
}

write_bitstream -force $outdir/top.bit
