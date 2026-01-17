open! Core
open! Hardcaml
open! Signal

let num_bits = 16

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; start : 'a
    ; finish : 'a
    ; data_in : 'a [@bits num_bits]
    ; data_in_valid : 'a
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { zeros_found : 'a With_valid.t [@bits num_bits]
    ; crossings_count : 'a With_valid.t [@bits num_bits]
    ; ready : 'a
    }
  [@@deriving hardcaml]
end

module States = struct
  type t =
    | Idle
    | Waiting_for_input
    | Normalizing
    | Done
  [@@deriving sexp_of, compare ~localize, enumerate]
end

let create scope ({ clock; clear; start; finish; data_in; data_in_valid } : _ I.t) : _ O.t
  =
  let spec = Reg_spec.create ~clock ~clear () in
  let open Always in
  let sm = State_machine.create (module States) spec in
  
  let%hw_var acc = Variable.reg spec ~width:num_bits in
  let%hw_var zeros_found = Variable.reg spec ~width:num_bits in
  let%hw_var crossings_count = Variable.reg spec ~width:num_bits in
  
  (* wrap around flag *)
  let%hw_var did_overflow = Variable.reg spec ~width:1 in
  
  let zeros_out = Variable.wire ~default:(zero num_bits) () in
  let crossings_out = Variable.wire ~default:(zero num_bits) () in
  let result_valid = Variable.wire ~default:gnd () in
  let ready_out = Variable.wire ~default:gnd () in

  let c_100 = of_int_trunc ~width:num_bits 100 in
  let c_50  = of_int_trunc ~width:num_bits 50 in
  let c_1   = of_int_trunc ~width:num_bits 1 in

  compile
    [ sm.switch
        [ ( Idle
          , [ ready_out <-- vdd
            ; when_
                start
                [ (* start 50 *)
                  acc <-- c_50
                ; zeros_found <-- zero num_bits
                ; crossings_count <-- zero num_bits
                ; did_overflow <-- gnd
                ; sm.set_next Waiting_for_input
                ]
            ] )
        ; ( Waiting_for_input
          , [ ready_out <-- vdd
            ; when_
                data_in_valid
                [ acc <-- acc.value +: data_in
                ; did_overflow <-- gnd
                ; sm.set_next Normalizing
                ]
            ; when_ finish [ sm.set_next Done ]
            ] )
        ; ( Normalizing
          , [ (* add 100 *)
              if_ (msb acc.value)
                [ acc <-- acc.value +: c_100 
                ; crossings_count <-- crossings_count.value +: c_1
                ; did_overflow <-- vdd 
                ]
              
              (* subtract 100 *)
              @@ elif (acc.value >=: c_100)
                   [ acc <-- acc.value -: c_100 
                   ; crossings_count <-- crossings_count.value +: c_1
                   ; did_overflow <-- vdd 
                   ]

              (* 3. normalized *)
              @@ else_
                   [ (* check for zeros *)
                     when_ (acc.value ==: zero num_bits) 
                       [ zeros_found <-- zeros_found.value +: c_1 ]

                     
                   ; sm.set_next Waiting_for_input
                   ]
            ] )
        ; ( Done
          , [ zeros_out <-- zeros_found.value
            ; crossings_out <-- crossings_count.value
            ; result_valid <-- vdd
            ; when_ finish [ sm.set_next Waiting_for_input ]
            ] )
        ]
    ];
    
  { zeros_found = { value = zeros_out.value; valid = result_valid.value } 
  ; crossings_count = { value = crossings_out.value; valid = result_valid.value } 
  ; ready = ready_out.value 
  }
;;

let hierarchical scope =
  let module Scoped = Hierarchy.In_scope (I) (O) in
  Scoped.hierarchical ~scope ~name:"divisibility_counter" create
;;