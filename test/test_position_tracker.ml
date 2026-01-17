open! Core
open! Hardcaml
open! Hardcaml_waveterm
open! Hardcaml_test_harness

module Dut = Hardcaml_demo_project.Position_tracker
module Harness = Cyclesim_harness.Make (Dut.I) (Dut.O)

let ( <--. ) = Bits.( <--. )

(* Test Scenario:
   1. In: 2    -> Acc: 2.    Wraps: 0. Hts 0? No. -> Crossings: 0.
   2. In: -900 -> Acc: 2.    Wraps: 9. Hts 0? No. -> Crossings: 9.
   3. In: -2   -> Acc: 0.    Wraps: 0. Hts 0? Yes.-> Crossings: 9 + 1 = 10. (Zero #1)
   4. In: -100 -> Acc: -100. Wraps: 1. Hts 0? Yes.-> Crossings: 10 + 1 = 11. (Zero #2)
      *Note: -100 wraps once to get to 0. Since it wrapped, we don't double count the zero landing.*
*)
let sample_inputs = [ -68; -30; 48; -5; 60; -55; -1; -99; 14; -82]

let simple_testbench (sim : Harness.Sim.t) =
  let inputs = Cyclesim.inputs sim in
  let outputs = Cyclesim.outputs sim in
  
  let cycle ?n () = Cyclesim.cycle ?n sim in

  let wait_for condition error_msg =
    let timeout = ref 2000 in
    while not (condition ()) do
      if !timeout = 0 then failwith ("TIMEOUT: " ^ error_msg);
      decr timeout;
      cycle ()
    done
  in

  let wait_for_ready () =
    wait_for (fun () -> Bits.to_bool !(outputs.ready)) "Stuck waiting for Ready"
  in

  let feed_input (n : int) =
    printf "Feeding input: %d\n" n;
    wait_for_ready ();
    inputs.data_in <--. n;
    inputs.data_in_valid := Bits.vdd;
    cycle ();
    inputs.data_in_valid := Bits.gnd;
    cycle ()
  in

  printf "Starting Simulation...\n";

  (* Reset & Start *)
  inputs.clear := Bits.vdd; cycle (); inputs.clear := Bits.gnd; cycle ();
  inputs.start := Bits.vdd; cycle (); inputs.start := Bits.gnd; cycle ();

  (* Feed Inputs *)
  List.iter sample_inputs ~f:feed_input;

  (* Finish *)
  printf "Sending Finish...\n";
  wait_for_ready ();
  inputs.finish := Bits.vdd; cycle (); inputs.finish := Bits.gnd; cycle ();

  (* Wait for Results *)
  printf "Waiting for Result...\n";
  wait_for (fun () -> Bits.to_bool !(outputs.zeros_found.valid)) "Stuck waiting for Result";

  let zeros = Bits.to_signed_int !(outputs.zeros_found.value) in
  let crossings = Bits.to_signed_int !(outputs.crossings_count.value) in
  
  print_s [%message "Results" (zeros : int) (crossings : int)];

  cycle ~n:2 ()
;;

let waves_config = Waves_config.no_waves

let%expect_test "Position tracker simple test" =
  Harness.run_advanced ~waves_config ~create:Dut.hierarchical simple_testbench;
  [%expect {|
    Starting Simulation...
    Feeding input: -68
    Feeding input: -30
    Feeding input: 48
    Feeding input: -5
    Feeding input: 60
    Feeding input: -55
    Feeding input: -1
    Feeding input: -99
    Feeding input: 14
    Feeding input: -82
    Sending Finish...
    Waiting for Result...
    (Results (zeros 3) (crossings 6))
    |}]
;;

let%expect_test "Position tracker with printed waves" =
  let display_rules =
    [ Display_rule.port_name_matches
        ~wave_format:(Bit_or Unsigned_int)
        (Re.Glob.glob "divisibility_counter*" |> Re.compile)
    ]
  in
  Harness.run_advanced
    ~create:Dut.hierarchical
    ~trace:`All_named
    ~print_waves_after_test:(fun waves ->
      Waveform.print
        ~display_rules
        ~signals_width:30
        ~display_width:100
        ~wave_width:2
        waves)
    simple_testbench;
  [%expect
    {|
    Starting Simulation...
    Feeding input: -68
    Feeding input: -30
    Feeding input: 48
    Feeding input: -5
    Feeding input: 60
    Feeding input: -55
    Feeding input: -1
    Feeding input: -99
    Feeding input: 14
    Feeding input: -82
    Sending Finish...
    Waiting for Result...
    (Results (zeros 3) (crossings 6))
    ┌Signals─────────────────────┐┌Waves───────────────────────────────────────────────────────────────┐
    │                            ││──────────────────┬───────────┬─────┬───────────┬───────────┬─────┬─│
    │divisibility_counter$acc    ││ 0                │50         │65518│82         │52         │100  │0│
    │                            ││──────────────────┴───────────┴─────┴───────────┴───────────┴─────┴─│
    │                            ││────────────────────────────────────┬─────────────────────────────┬─│
    │divisibility_counter$crossin││ 0                                  │1                            │2│
    │                            ││────────────────────────────────────┴─────────────────────────────┴─│
    │divisibility_counter$i$clear││──────┐                                                             │
    │                            ││      └─────────────────────────────────────────────────────────────│
    │divisibility_counter$i$clock││┌──┐  ┌──┐  ┌──┐  ┌──┐  ┌──┐  ┌──┐  ┌──┐  ┌──┐  ┌──┐  ┌──┐  ┌──┐  ┌─│
    │                            ││   └──┘  └──┘  └──┘  └──┘  └──┘  └──┘  └──┘  └──┘  └──┘  └──┘  └──┘ │
    │                            ││────────────────────────┬─────────────────┬───────────┬─────────────│
    │divisibility_counter$i$data_││ 0                      │65468            │65506      │48           │
    │                            ││────────────────────────┴─────────────────┴───────────┴─────────────│
    │divisibility_counter$i$data_││                        ┌─────┐           ┌─────┐     ┌─────┐       │
    │                            ││────────────────────────┘     └───────────┘     └─────┘     └───────│
    │divisibility_counter$i$finis││                                                                    │
    │                            ││────────────────────────────────────────────────────────────────────│
    │divisibility_counter$i$start││            ┌─────┐                                                 │
    │                            ││────────────┘     └─────────────────────────────────────────────────│
    │divisibility_counter$o$cross││                                                                    │
    │                            ││────────────────────────────────────────────────────────────────────│
    │                            ││────────────────────────────────────────────────────────────────────│
    │divisibility_counter$o$cross││ 0                                                                  │
    │                            ││────────────────────────────────────────────────────────────────────│
    │divisibility_counter$o$ready││──────────────────────────────┐           ┌─────┐     ┌─────┐       │
    │                            ││                              └───────────┘     └─────┘     └───────│
    │divisibility_counter$o$zeros││                                                                    │
    │                            ││────────────────────────────────────────────────────────────────────│
    │                            ││────────────────────────────────────────────────────────────────────│
    │divisibility_counter$o$zeros││ 0                                                                  │
    │                            ││────────────────────────────────────────────────────────────────────│
    │                            ││────────────────────────────────────────────────────────────────────│
    │divisibility_counter$zeros_f││ 0                                                                  │
    │                            ││────────────────────────────────────────────────────────────────────│
    └────────────────────────────┘└────────────────────────────────────────────────────────────────────┘
    |}]
;;