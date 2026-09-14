(*{{{ Copyright (c) 2012 Anil Madhavapeddy <anil@recoil.org>
 *
 * Permission to use, copy, modify, and distribute this software for any
 * purpose with or without fee is hereby granted, provided that the above
 * copyright notice and this permission notice appear in all copies.
 *
 * THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
 * WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
 * MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
 * ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
 * WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
 * ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
 * OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
 *
  }}}*)

open Transfer

module Make (IO : S.IO) = struct
  open IO

  type reader = unit -> Transfer.chunk IO.t
  type writer = string -> unit IO.t

  module Chunked = struct
    let malformed state message =
      state := `Malformed message;
      failwith ("Malformed chunked body: " ^ message)

    let truncated state =
      state := `Truncated;
      raise End_of_file

    let remaining_length chunk remaining =
      let read_len = Int64.of_int (String.length chunk) in
      Int64.sub remaining read_len

    let read_chunk ic size =
      let max_read_len = Int64.of_int 0x8000 in
      let len = min size max_read_len in
      read ic (Int64.to_int len)

    let rec junk_until_empty_line state ic =
      read_line ic >>= function
      | None -> truncated state
      | Some "" -> return ()
      | Some _trailer -> junk_until_empty_line state ic

    let read ~remaining ~state ic () =
      match !state with
      | `Done -> return Done
      | `Malformed message -> malformed state message
      | `Truncated -> truncated state
      | `Active ->
        let read_chunk_fragment () =
          read_chunk ic !remaining >>= fun chunk ->
          if String.length chunk = 0 then truncated state;
          remaining := remaining_length chunk !remaining;
          if !remaining = 0L then
            read_line ic >>= function
            | Some "" -> return chunk
            | None -> truncated state
            | Some _ -> malformed state "missing CRLF after chunk data"
          else return chunk
        in
        if !remaining = 0L then
          read_line ic >>= function
          | None -> truncated state
          | Some chunk_size_hex -> (
              match
                Http.Private.Parser.parse_chunk_length
                  (chunk_size_hex ^ "\r\n")
              with
              | Error Partial -> malformed state "truncated chunk-size line"
              | Error (Msg message) -> malformed state message
              | Ok (0L, _consumed) ->
                  junk_until_empty_line state ic >>= fun () ->
                  state := `Done;
                  return Done
              | Ok (count, _consumed) -> (
                  remaining := count;
                  read_chunk_fragment () >>= fun buf -> return (Chunk buf)))
        else read_chunk_fragment () >>= fun buf -> return (Chunk buf)

    let write oc buf =
      let len = String.length buf in
      (* do NOT send empty chunks, as it signals the end of the
         chunked body *)
      if len <> 0 then
        write oc (Printf.sprintf "%x\r\n" len) >>= fun () ->
        write oc buf >>= fun () -> write oc "\r\n"
      else return ()
  end

  module Fixed = struct
    let read ~remaining ic () =
      (* TODO functorise string to a bigbuffer *)
      match !remaining with
      | 0L -> return Done
      | len -> (
          let max_read_len = Int64.of_int 0x8000 in
          let read_len = Int64.to_int (min len max_read_len) in
          read ic read_len >>= function
          | "" -> return Done
          | buf ->
              remaining :=
                Int64.sub !remaining (Int64.of_int (String.length buf));
              return
                (match !remaining with 0L -> Final_chunk buf | _ -> Chunk buf))

    (* TODO enforce that the correct length is written? *)
    let write = write
  end

  module Unknown = struct
    (* If we have no idea, then read until EOF (connection shutdown by
       the remote party). *)
    let read ic () =
      read ic 4096 >>= fun buf ->
      if buf = "" then return Done else return (Chunk buf)

    let write = write
  end

  let write_and_flush fn oc buf = fn oc buf >>= fun () -> IO.flush oc

  let make_reader = function
    | Chunked -> Chunked.read ~remaining:(ref 0L) ~state:(ref `Active)
    | Fixed len when len < 0L -> invalid_arg "Negative fixed transfer length"
    | Fixed len -> Fixed.read ~remaining:(ref len)
    | Unknown -> Unknown.read

  let write_ignore_blank writer io s =
    if String.length s = 0 then return () else writer io s

  let make_writer ~flush mode =
    (match mode with
    | Fixed len when len < 0L -> invalid_arg "Negative fixed transfer length"
    | Chunked | Fixed _ | Unknown -> ());
    let write =
      match mode with
      | Chunked -> Chunked.write
      | Fixed _ -> Fixed.write
      | Unknown -> Unknown.write
    in
    match flush with
    | false -> write
    | true -> write_and_flush write |> write_ignore_blank

  let read reader = reader ()
  let write writer buf = writer buf
end
