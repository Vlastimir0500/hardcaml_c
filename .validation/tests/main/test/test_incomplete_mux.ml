open! Core
open Hardcaml

(* The last case of a mux is repeated for larger selects. The C simulator must agree with
   Cyclesim. *)
let%expect_test "mux with fewer cases than the select allows" =
  let test ~select_width values =
    let circuit () =
      let open Signal in
      let select = input "select" select_width in
      let data = List.map values ~f:(of_unsigned_int ~width:8) in
      Circuit.create_exn ~name:"mux" [ output "o" (mux select data) ]
    in
    let run create =
      let sim : Cyclesim.t_port_list = create (circuit ()) in
      List.init (1 lsl select_width) ~f:(fun select ->
        Cyclesim.in_port sim "select" := Bits.of_unsigned_int ~width:select_width select;
        Cyclesim.cycle sim;
        Bits.to_unsigned_int !(Cyclesim.out_port sim "o"))
    in
    let expected = run (fun c -> Cyclesim.create c) in
    let actual = run (fun c -> Hardcaml_c.Cyclesim.create c) in
    print_s [%message (expected : int list) (actual : int list)];
    printf "%b\n" ([%equal: int list] expected actual)
  in
  test ~select_width:2 [ 1; 2; 7 ];
  [%expect
    {|
    ((expected (1 2 7 7)) (actual (1 2 7 7)))
    true
    |}];
  test ~select_width:2 [ 0xAA; 0x55 ];
  [%expect
    {|
    ((expected (170 85 85 85)) (actual (170 85 85 85)))
    true
    |}]
;;
