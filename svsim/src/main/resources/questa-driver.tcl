# SPDX-License-Identifier: Apache-2.0
# Keep the transcript in the simulator log. Only svsim replies go to stdout.
onerror {quit -code 1 -f}
onbreak {quit -code 1 -f}
fconfigure stdout -translation lf -buffering line
quietly source [file join [file dirname $env(SVSIM_SIMULATION_LOG)] ports.tcl]

proc drive {id value} {
    global ports
    set path [lindex $ports [scan $id %x]]
    if {[string index $value 0] eq "-"} {
        set width [scan [examine -binary $path] %d]
        set value [format %llx [expr {(1 << $width) + [scan $value %llx]}]]
    }
    force -deposit $path 16#$value
}

proc sample {id signed} {
    global ports
    set raw [examine -binary [lindex $ports [scan $id %x]]]
    if {![regexp {^([0-9]+)'[bB](.+)$} $raw -> width bits]} {
        error "Unexpected QuestaSim value $raw"
    }
    # Match the two-state svBitVecVal used by the DPI driver.
    set bits [string map -nocase {x 0 z 0} $bits]
    set value [scan $bits %llb]
    if {$signed && [string index $bits 0] eq "1"} {
        set value [expr {$value - (1 << $width)}]
    }
    return [list $width $value]
}

proc advance {steps} {
    global env
    if {$steps == 0 || ![info exists env(SVSIM_TICK)]} {
        run $steps
    } else {
        lassign $env(SVSIM_TICK) magnitude unit
        run [expr {$magnitude * $steps}] $unit
    }
}

proc tick {id spec sentinel} {
    if {![regexp {^(-?\w+),(-?\w+)-(\w+)\*(\w+)$} $spec -> low high delay count]} {
        error "Invalid tick command $spec"
    }
    set delay [scan $delay %x]
    set count [scan $count %x]
    if {$sentinel ne ""} {
        lassign [split $sentinel =] port expected
        set expected [scan $expected %llx]
    }
    for {set i 0} {$i < $count} {incr i} {
        if {$sentinel ne "" && [lindex [sample $port 0] 1] == $expected} {break}
        drive $id $low
        advance $delay
        drive $id $high
        advance $delay
    }
    return [format "b 00000040 %x" $i]
}

proc dispatch {line} {
    global env tracing logOffset
    lassign [split $line] op a b c
    switch -- $op {
        S {drive $a $b}
        G {
            lassign [sample $b [expr {$a eq "s"}]] width value
            return [format "b %08x %llx" $width $value]
        }
        T {return [tick $a $b $c]}
        R {advance [scan $a %x]}
        W {
            if {$a && !$tracing} {
                vcd file "$env(SVSIM_SIMULATION_TRACE).vcd"
                vcd add -r /svsimTestbench/dut/*
                set tracing 1
            }
            if {$tracing} {
                if {$a} {vcd on} else {vcd off}
            }
        }
        L {
            set f [open $env(SVSIM_SIMULATION_LOG) r]
            seek $f $logOffset
            set text [read $f]
            set logOffset [tell $f]
            close $f
            return [format "l %08x %s" [string length $text] $text]
        }
        default {error "Unknown svsim command $op"}
    }
    return "k ack"
}

proc svsimMain {} {
    global env tracing logOffset
    set tracing 0
    set logOffset 0
    set count 0
    set limit -1
    if {[info exists env(SVSIM_EXECUTION_SCRIPT_LIMIT)]} {
        set limit $env(SVSIM_EXECUTION_SCRIPT_LIMIT)
    }
    if {[info exists env(SVSIM_EXECUTION_SCRIPT)]} {
        set script [open $env(SVSIM_EXECUTION_SCRIPT) w]
    }
    puts stdout "r ready"
    while {[gets stdin command] >= 0} {
        incr count
        if {[info exists script] && ($limit < 0 || $count <= $limit)} {
            puts $script "$count> $command"
        }
        if {$command eq "D"} {break}
        if {[catch {dispatch $command} reply]} {
            puts stdout "e [string map [list \n { }] $reply]"
            quit -code 1 -f
        }
        puts stdout $reply
    }
    if {[info exists script]} {close $script}
    quit -f
}
svsimMain
