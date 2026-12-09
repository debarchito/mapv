open Mapv
open Mapv.Core
open Mapv.Bytecode

module H = Heap.Make (Heap.Tracing)
module VM = Vm.Make (H) (Vm.Tracing)
module Loader = Loader.Make (H) (VM)

let make_program () =
  let main =
    let a = Asm.create () in
    let open Instr in
    Asm.emit a (LoadK (1, 1)) |> ignore;
    Asm.emit a (Create (2, 1)) |> ignore;
    Asm.emit a (Load (3, 0)) |> ignore;
    Asm.emit a (Resume (4, 2, 3)) |> ignore;
    Asm.emit a (Copy (1, 2)) |> ignore;
    Asm.emit a (Load (3, 100)) |> ignore;
    Asm.emit a (Resume (6, 1, 3)) |> ignore;
    Asm.emit a (Add (1, 5, 6)) |> ignore;
    Asm.emit a (Load (6, 200)) |> ignore;
    Asm.emit a (Resume (6, 2, 6)) |> ignore;
    Asm.emit a (Add (7, 5, 6)) |> ignore;
    Asm.emit a Halt |> ignore;
    a
  in
  let fiber =
    let a = Asm.create () in
    let open Instr in
    Asm.emit a (Load (1, 10)) |> ignore;
    Asm.emit a (Load (2, 5)) |> ignore;
    Asm.emit a (Perform (3, 1, 2)) |> ignore;
    Asm.emit a (Ret 3) |> ignore;
    a
  in
  let pack name a =
    let r = Asm.link a in
    { Serializer.name; arity = 0; code = r.Asm.program }
  in
  {
    Serializer.edition = Serializer.edition;
    imports = [||];
    constants = [||];
    funcs = [| pack "main" main; pack "fiber" fiber |];
    debug = [||];
  }

let status_name = function
  | `Running -> "running"
  | `Suspended -> "suspended"
  | `New -> "new"

let () =
  let path = "_effects_multishot.mapvt" in
  let session = Session.create (Session.Post_dump { path }) in
  let heap_ctx =
    Heap.Tracing.make ~max_chunks:Config.default.heap.max_chunks
      ~chunk_size:Config.default.heap.chunk_size ~sample_rate:1
  in
  let vm_ctx = Vm.Tracing.make () in
  Heap.Tracing.set_bus heap_ctx (Session.bus session);
  Vm.Tracing.set_bus vm_ctx (Session.bus session);
  let vm = Loader.load (make_program ()) Config.default heap_ctx vm_ctx in
  Session.run session (module VM) vm;

  Printf.printf "op      = %s\n" (Value.to_string (VM.get_reg vm 4));
  Printf.printf "payload = %s\n" (Value.to_string (VM.get_reg vm 5));
  Printf.printf "first   = %s\n" (Value.to_string (VM.get_reg vm 1));
  Printf.printf "second  = %s\n" (Value.to_string (VM.get_reg vm 7));

  let t = Trace.Serializer.deserialize_from_file path in
  Printf.printf "trace       = %s (%d events)\n" path t.Trace.Serializer.Read.head;
  Printf.printf "  Create  = %d\n" (Array.length t.vm.con_news);
  Printf.printf "  Perform = %d\n" (Array.length t.vm.con_yields);
  Printf.printf "  Resume  = %d\n" (Array.length t.vm.con_resumes);
  Printf.printf "  Copy    = %d\n" (Array.length t.vm.con_copies);
  let model = Viz.Trace_model.of_read t in
  List.iter
    (fun (cid, birth, status, yields, resumes) ->
      Printf.printf "  con_%d: %s (born %d, perform %d, resume %d)\n" cid
        (status_name status) birth yields resumes)
    (Viz.Trace_model.continuations_at model t.head)
