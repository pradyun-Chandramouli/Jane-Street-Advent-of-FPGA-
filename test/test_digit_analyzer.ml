open! Core
open! Hardcaml
open! Hardcaml_waveterm
open! Hardcaml_test_harness

module Dut = Hardcaml_demo_project.Digit_analyzer
module Harness = Cyclesim_harness.Make (Dut.I) (Dut.O)

let ( <--. ) = Bits.( <--. )

(* Input: (Value, Keep_K) *)
let inputs_data = [ (95924, 2); (18597, 2) ]

let testbench (sim : Harness.Sim.t) =
  let inputs = Cyclesim.inputs sim in
  let outputs = Cyclesim.outputs sim in
  
  let cycle ?n () = Cyclesim.cycle ?n sim in
  
  let wait_for_ready () =
    let timeout = ref 1000 in
    while not (Bits.to_bool !(outputs.ready)) && !timeout > 0 do
      decr timeout;
      cycle ();
    done;
    if !timeout = 0 then failwith "Timeout waiting for ready";
  in

  printf "Starting Digit Analyzer Sum Test...\n";

  (* 1. Reset *)
  inputs.clear := Bits.vdd; cycle (); inputs.clear := Bits.gnd; cycle ();
  
  (* 2. Feed Numbers *)
  List.iter inputs_data ~f:(fun (val_in, k_in) ->
    wait_for_ready ();
    printf "Sending Input: %d (Keep %d)\n" val_in k_in;
    
    inputs.data_in <--. val_in;
    inputs.target_length <--. k_in;
    inputs.start := Bits.vdd;
    cycle ();
    inputs.start := Bits.gnd;
    
    (* Wait for it to return to Idle (Ready=1) before sending next *)
    cycle (); (* Ensure start is registered *)
    wait_for_ready ();
  );

  (* 3. Finish *)
  printf "Sending Finish...\n";
  inputs.finish := Bits.vdd;
  cycle ();
  inputs.finish := Bits.gnd;

  (* 4. Wait for Grand Total *)
  let timeout = ref 100 in
  while not (Bits.to_bool !(outputs.grand_total.valid)) && !timeout > 0 do
    decr timeout;
    cycle ();
  done;

  if !timeout = 0 then printf "TIMEOUT Waiting for Result\n"
  else 
    let total = Bits.to_int_trunc !(outputs.grand_total.value) in
    printf "Grand Total: %d\n" total;

  cycle ~n:5 ()
;;

let waves_config = Waves_config.no_waves

let%expect_test "Digit Analyzer Logic" =
  Harness.run_advanced ~waves_config ~create:Dut.hierarchical testbench;
  [%expect {|
    Starting Digit Analyzer Sum Test...
    Sending Input: 95924 (Keep 2)
    Sending Input: 18597 (Keep 2)
    Sending Finish...
    Grand Total: 167
    |}]
;;