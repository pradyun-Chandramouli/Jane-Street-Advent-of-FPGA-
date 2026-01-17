open! Core
open! Hardcaml
open! Signal

(* Constraints *)
let num_bits = 16
let addr_bits = 5 (* Up to 32 digits per number *)
let data_bits = 4 (* Digits 0-9 *)

module I = struct
  type 'a t =
    { clock : 'a
    ; clear : 'a
    ; start : 'a      
    ; finish : 'a     
    ; data_in : 'a [@bits num_bits]
    ; target_length : 'a [@bits addr_bits] 
    }
  [@@deriving hardcaml]
end

module O = struct
  type 'a t =
    { grand_total : 'a With_valid.t [@bits num_bits]
    ; ready : 'a      
    }
  [@@deriving hardcaml]
end

module States = struct
  type t =
    | Idle
    | Decompose          
    | Prep_Selection     
    | Setup_Scan_Addr    
    | Read_Wait          
    | Check_Value        
    | Emit_Digit         
    | Accumulate         
    | Done               
  [@@deriving sexp_of, compare ~localize, enumerate]
end

(*  mod div 10  *)
let div_mod_10 (x : Signal.t) =
  let w = width x in
  let magic_const = of_int_trunc ~width:17 52429 in
  let product = (uresize x ~width:(w + 17)) *+ (uresize magic_const ~width:(w + 17)) in
  let quotient = select product ~high:(width product - 1) ~low:19 in
  let quotient_16 = uresize quotient ~width:w in
  let ten = of_int_trunc ~width:w 10 in
  let rem = x -: uresize (quotient_16 *+ ten) ~width:w in
  (quotient_16, rem)
;;

let create scope ({ clock; clear; start; finish; data_in; target_length } : _ I.t) : _ O.t =
  let spec = Reg_spec.create ~clock ~clear () in
  let open Always in
  let sm = State_machine.create (module States) spec in


  let c_1_addr = of_int_trunc ~width:addr_bits 1 in
  let c_10 = of_int_trunc ~width:num_bits 10 in
  let c_9_data = of_int_trunc ~width:data_bits 9 in

  let ram_we = Variable.wire ~default:gnd () in
  let ram_waddr = Variable.wire ~default:(zero addr_bits) () in
  let ram_wdata = Variable.wire ~default:(zero data_bits) () in
  let ram_raddr = Variable.wire ~default:(zero addr_bits) () in

  let ram = Ram.create ~size:32 ~collision_mode:Read_before_write
    ~write_ports:[| { write_clock=clock; write_address=ram_waddr.value; write_enable=ram_we.value; write_data=ram_wdata.value } |]
    ~read_ports:[| { read_clock=clock; read_address=ram_raddr.value; read_enable=vdd } |] () 
  in
  let ram_data = ram.(0) in

  (* regs *)
  let%hw_var grand_total = Variable.reg spec ~width:num_bits in
  let%hw_var temp_input = Variable.reg spec ~width:num_bits in
  let%hw_var total_digits = Variable.reg spec ~width:addr_bits in
  let%hw_var digits_needed = Variable.reg spec ~width:addr_bits in
  let%hw_var current_reconstructed = Variable.reg spec ~width:num_bits in
  let%hw_var window_start = Variable.reg spec ~width:addr_bits in 
  let%hw_var scan_ptr = Variable.reg spec ~width:addr_bits in
  let%hw_var max_val = Variable.reg spec ~width:data_bits in
  let%hw_var max_idx = Variable.reg spec ~width:addr_bits in

  (* outputs *)
  let result_out = Variable.wire ~default:(zero num_bits) () in
  let result_valid = Variable.wire ~default:gnd () in
  let ready_out = Variable.wire ~default:gnd () in

  compile
    [ sm.switch
        [ ( Idle
          , [ ready_out <-- vdd
            ; when_ start
                [ temp_input <-- data_in
                ; total_digits <-- zero addr_bits
                ; sm.set_next Decompose
                ]
            ; when_ finish
                [ sm.set_next Done ]
            ] )

        ; ( Decompose
          , 
            let quotient, remainder = div_mod_10 temp_input.value in
            [ ram_we <-- vdd
            ; ram_waddr <-- total_digits.value
            ; ram_wdata <-- uresize remainder ~width:data_bits
            
            ; total_digits <-- total_digits.value +: c_1_addr
            ; temp_input <-- quotient
            
            ; when_ (temp_input.value <: c_10)
                [ digits_needed <-- target_length
                ; current_reconstructed <-- zero num_bits
                ; sm.set_next Prep_Selection 
                ]
            ] )

        ; ( Prep_Selection
          , [ if_ (digits_needed.value ==: zero addr_bits)
                [ sm.set_next Accumulate ]
              @@ else_
                   [ when_ (current_reconstructed.value ==: zero num_bits)
                       [ window_start <-- total_digits.value -: c_1_addr ]
                     
                   ; scan_ptr <-- window_start.value
                   ; max_val <-- zero data_bits
                   ; max_idx <-- window_start.value
                   ; sm.set_next Setup_Scan_Addr
                   ]
            ] )

        ; ( Setup_Scan_Addr
          , [ ram_raddr <-- scan_ptr.value
            ; sm.set_next Read_Wait 
            ] )

        ; ( Read_Wait
          , [ ram_raddr <-- scan_ptr.value 
            ; sm.set_next Check_Value 
            ] )

        ; ( Check_Value
          , 
            let limit = digits_needed.value -: c_1_addr in
            [ 
              if_ (ram_data >: max_val.value)
                [ max_val <-- ram_data
                ; max_idx <-- scan_ptr.value
                ]
              @@ elif (ram_data ==: c_9_data)
                 [ max_val <-- ram_data
                 ; max_idx <-- scan_ptr.value
                 ; scan_ptr <-- zero addr_bits 
                 ]
              @@ else_ []

            ; if_ (scan_ptr.value ==: limit) 
                [ sm.set_next Emit_Digit ] 
              @@ elif (scan_ptr.value ==: zero addr_bits)
                [ sm.set_next Emit_Digit ]
              @@ else_
                [ scan_ptr <-- scan_ptr.value -: c_1_addr 
                ; sm.set_next Setup_Scan_Addr
                ]
            ] )

        ; ( Emit_Digit
          , 
            let next_val = uresize (current_reconstructed.value *+ c_10) ~width:num_bits in
            [ current_reconstructed <-- next_val +: uresize max_val.value ~width:num_bits
            ; digits_needed <-- digits_needed.value -: c_1_addr
            ; window_start <-- max_idx.value -: c_1_addr
            ; sm.set_next Prep_Selection
            ] )

        ; ( Accumulate
          , [ grand_total <-- grand_total.value +: current_reconstructed.value
            ; sm.set_next Idle 
            ] )

        ; ( Done
          , [ result_out <-- grand_total.value
            ; result_valid <-- vdd
            ; sm.set_next Idle 
            ] )
        ]
    ];

  { grand_total = { value = result_out.value; valid = result_valid.value }
  ; ready = ready_out.value
  }
;;

let hierarchical scope =
  let module Scoped = Hierarchy.In_scope (I) (O) in
  Scoped.hierarchical ~scope ~name:"digit_analyzer" create
;;