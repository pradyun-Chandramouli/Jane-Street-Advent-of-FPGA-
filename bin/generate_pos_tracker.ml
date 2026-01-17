open! Core
open! Hardcaml
open! Hardcaml_demo_project

let generate_position_counter_rtl () =
  let module C = Circuit.With_interface (Position_tracker.I) (Position_tracker.O) in
  let scope = Scope.create ~auto_label_hierarchical_ports:true () in
  let circuit =
    C.create_exn ~name:"position_counter_top" (Position_tracker.hierarchical scope)
  in
  let rtl_circuits =
    Rtl.create ~database:(Scope.circuit_database scope) Verilog [ circuit ]
  in
  let rtl = Rtl.full_hierarchy rtl_circuits |> Rope.to_string in
  print_endline rtl
;;

let position_counter_rtl_command =
  Command.basic
    ~summary:"Print Verilog RTL for position_counter_top (full hierarchy)"
    [%map_open.Command
      let () = return () in
      fun () -> generate_position_counter_rtl ()]
;;

let () =
  Command_unix.run
    (Command.group
       ~summary:"RTL generators"
       [ "position-counter", position_counter_rtl_command ])
;;
