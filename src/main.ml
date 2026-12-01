open Stdlib

let string_to_char_list s =
  let n = String.length s in
  let rec aux i acc =
    if i < 0 then acc
    else aux (i - 1) (String.get s i :: acc)
  in
  aux (n - 1) []

let char_list_to_string cl =
  let buf = Buffer.create 16 in
  List.iter (Buffer.add_char buf) cl;
  Buffer.contents buf

let read_file filename =
  In_channel.with_open_text filename In_channel.input_all

let read_binary_file filename =
  In_channel.with_open_bin filename (fun ch ->
    let len = in_channel_length ch in
    really_input_string ch len
  )

let print_wit_usage executable =
  Printf.eprintf "Usage: %s [--component] <file>\n       %s --run-component <file> <export> [u32 ...]\n"
    executable executable

let parse_wit_file filename =
  let input = read_file filename in
  let fuel = 10000 in
  match Wit_parser.parse_wit fuel (string_to_char_list input) with
  | None ->
      Printf.printf "Parse error\n";
      exit 1
  | Some pkg ->
      Printf.printf "Successfully parsed WIT package:\n";
      Printf.printf "  Namespace:  %s\n" (char_list_to_string pkg.Wit_ast.pkg_namespace);
      Printf.printf "  Name:       %s\n" (char_list_to_string pkg.Wit_ast.pkg_name);
      (match pkg.Wit_ast.pkg_version with
       | None -> ()
       | Some v -> Printf.printf "  Version:    %s\n" (char_list_to_string v));
      Printf.printf "  Interfaces: %d\n" (List.length pkg.Wit_ast.pkg_interfaces);
      Printf.printf "  Worlds:     %d\n" (List.length pkg.Wit_ast.pkg_worlds)

let parse_component_file filename =
  let input = read_binary_file filename in
  if not (String.starts_with ~prefix:"\000asm\013\000\001\000" input) then (
    print_endline "Parse error: invalid preamble: expected a WebAssembly component binary";
    exit 1
  );
  let chars = string_to_char_list input in
  match Component_binary_parser.run_parse_component_str chars with
  | Datatypes.Coq_inl _ ->
      Printf.printf "Successfully parsed component binary\n"
  | Datatypes.Coq_inr err ->
      Printf.printf "Parse error: %s\n" (char_list_to_string err);
      exit 1


let rec positive_of_int n =
  if n = 1 then BinNums.Coq_xH
  else if n land 1 = 0 then BinNums.Coq_xO (positive_of_int (n lsr 1))
  else BinNums.Coq_xI (positive_of_int (n lsr 1))

let n_of_int n =
  if n = 0 then BinNums.N0 else BinNums.Npos (positive_of_int n)

let rec int_of_positive = function
  | BinNums.Coq_xH -> 1
  | BinNums.Coq_xO n -> 2 * int_of_positive n
  | BinNums.Coq_xI n -> 2 * int_of_positive n + 1

let int_of_n = function
  | BinNums.N0 -> 0
  | BinNums.Npos n -> int_of_positive n

let run_component_file filename export args =
  let args = List.map (fun arg ->
    let n = int_of_string arg in
    if n < 0 || n > 4294967295 then invalid_arg "argument outside u32 range";
    n_of_int n) args in
  match Component_execution.run_component_binary 10000
    (string_to_char_list (read_binary_file filename))
    (string_to_char_list export) args with
  | Some values ->
      Printf.printf "%s\n" (String.concat " " (List.map
        (fun n -> string_of_int (int_of_n n)) values))
  | None ->
      Printf.eprintf "Component execution failed (unsupported, invalid, trapped, or out of fuel)\n";
      exit 1

let main () =
  if Array.length Sys.argv >= 4 && Sys.argv.(1) = "--run-component" then
    run_component_file Sys.argv.(2) Sys.argv.(3)
      (Array.to_list (Array.sub Sys.argv 4 (Array.length Sys.argv - 4)))
  else (
  if Array.length Sys.argv < 2 || Array.length Sys.argv > 3 then (
    print_wit_usage Sys.argv.(0);
    exit 1
  );
  let parse_component,
      filename =
    if Array.length Sys.argv = 3 && Sys.argv.(1) = "--component" then
      true, Sys.argv.(2)
    else
      false, Sys.argv.(1)
  in
  if parse_component then
    parse_component_file filename
  else
    parse_wit_file filename)

let () =
  try main () with
  | Invalid_argument msg | Failure msg | Sys_error msg ->
      Printf.eprintf "Error: %s\n" msg;
      exit 1
