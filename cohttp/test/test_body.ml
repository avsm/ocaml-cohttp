let test_if_body_empty () =
  let tests =
    Cohttp.Body.
      [
        ("empty string", of_string "", true);
        ("empty list of strings", of_string_list [], true);
        ("list of strings with empty bytes", of_string_list [ ""; ""; "" ], true);
        ("non empty list of strings", of_string_list [ ""; "foo"; "bar" ], false);
      ]
  in
  List.iter
    (fun (name, body, expected) ->
      Alcotest.(check bool) name (Cohttp.Body.is_empty body) expected)
    tests

module String_io = Cohttp.Private.String_io
module Transfer_io = Cohttp.Private.Transfer_io.Make (String_io.M)
module Request_io = Cohttp.Request.Private.Make (String_io.M)

let drain_chunked input =
  let reader =
    Transfer_io.make_reader Cohttp.Transfer.Chunked (String_io.open_in input)
  in
  let rec loop chunks =
    match Transfer_io.read reader with
    | Cohttp.Transfer.Chunk chunk -> loop (chunk :: chunks)
    | Final_chunk chunk -> List.rev (chunk :: chunks)
    | Done -> List.rev chunks
  in
  loop []

let invalid_chunk_size_is_an_error () =
  List.iter
    (fun input ->
      match drain_chunked input with
      | exception Failure _ -> ()
      | exception exn ->
          Alcotest.failf "unexpected exception: %s" (Printexc.to_string exn)
      | _ -> Alcotest.fail "invalid chunk size ended the body cleanly")
    [ "nope\r\n"; "\r\n"; ";extension\r\n" ]

let truncated_chunked_body_is_an_error () =
  List.iter
    (fun input ->
      match drain_chunked input with
      | exception End_of_file -> ()
      | exception exn ->
          Alcotest.failf "unexpected exception: %s" (Printexc.to_string exn)
      | _ -> Alcotest.fail "truncated chunked body ended cleanly")
    [
      "";
      "3\r\nab";
      "3\r\nabc";
      "3\r\nabc\r\n";
      "0\r\n";
      "0\r\nTrailer: value\r\n";
    ]

let malformed_chunk_delimiter_is_an_error () =
  let input =
    String_io.open_in
      "1\r\naX\r\n0\r\n\r\nGET /next HTTP/1.1\r\nHost: example.test\r\n\r\n"
  in
  let reader = Transfer_io.make_reader Cohttp.Transfer.Chunked input in
  let rejects () =
    match Transfer_io.read reader with
    | exception Failure _ -> ()
    | exception exn ->
        Alcotest.failf "unexpected exception: %s" (Printexc.to_string exn)
    | _ -> Alcotest.fail "malformed chunk delimiter ended the body cleanly"
  in
  rejects ();
  rejects ()

let valid_chunked_body () =
  Alcotest.(check (list string)) "chunks" [ "abc"; "de" ]
    (drain_chunked "3\r\nabc\r\n2\r\nde\r\n0\r\nTrailer: value\r\n\r\n")

let completed_chunked_body_stays_done () =
  let input =
    String_io.open_in
      "0\r\n\r\nGET /next HTTP/1.1\r\nHost: example.test\r\n\r\n"
  in
  let reader = Transfer_io.make_reader Cohttp.Transfer.Chunked input in
  Alcotest.(check bool) "first read" true
    (Transfer_io.read reader = Cohttp.Transfer.Done);
  Alcotest.(check bool) "repeated read" true
    (Transfer_io.read reader = Cohttp.Transfer.Done);
  match Request_io.read input with
  | `Ok request ->
      Alcotest.(check string) "next request remains readable" "/next"
        (Cohttp.Request.resource request)
  | `Eof -> Alcotest.fail "next request was unexpectedly consumed"
  | `Invalid message -> Alcotest.fail message

let () = Printexc.record_backtrace true

let () =
  Alcotest.run "test_body"
    [
      ( "Query body information",
        [ ("Check if body is empty", `Quick, test_if_body_empty) ] );
      ( "Chunked framing",
        [
          ("valid body", `Quick, valid_chunked_body);
          ( "completed body stays done",
            `Quick,
            completed_chunked_body_stays_done );
          ("invalid chunk size", `Quick, invalid_chunk_size_is_an_error);
          ("premature EOF", `Quick, truncated_chunked_body_is_an_error);
          ( "invalid chunk delimiter",
            `Quick,
            malformed_chunk_delimiter_is_an_error );
        ] );
    ]
