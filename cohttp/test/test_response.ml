open Cohttp
module String_io = Cohttp.Private.String_io
module Response_io = Response.Private.Make (String_io.M)

let t_encoding =
  Alcotest.testable
    (fun fmt e -> Format.pp_print_string fmt (Transfer.string_of_encoding e))
    ( = )

let check_encoding name expected response =
  Alcotest.check t_encoding name expected (Response.encoding response)

let check_no_framing_headers name response =
  let headers = Response.headers response in
  Alcotest.(check (option string))
    (name ^ ": no transfer-encoding header")
    None
    (Header.get headers "transfer-encoding");
  Alcotest.(check (option string))
    (name ^ ": no content-length header")
    None
    (Header.get headers "content-length")

let bodyless_statuses =
  [
    `Continue;
    `Switching_protocols;
    `Processing;
    `Checkpoint;
    `No_content;
    `Not_modified;
    `Code 199;
  ]

let iter_bodyless f =
  List.iter
    (fun status -> f (Code.string_of_status status) status)
    bodyless_statuses

let default_encoding_is_chunked () =
  check_encoding "unspecified encoding defaults to chunked" Transfer.Chunked
    (Response.make ())

let explicit_encoding_is_used () =
  check_encoding "explicit encoding is used" (Transfer.Fixed 5L)
    (Response.make ~status:`OK ~encoding:(Transfer.Fixed 5L) ())

let encoding_from_headers () =
  check_encoding "encoding taken from supplied headers" (Transfer.Fixed 42L)
    (Response.make ~status:`OK
       ~headers:(Header.of_list [ ("content-length", "42") ])
       ())

let bodyless_has_no_encoding () =
  iter_bodyless (fun name status ->
      let r = Response.make ~status () in
      check_encoding (name ^ " is not chunked by default") Transfer.Unknown r;
      check_no_framing_headers name r)

let bodyless_ignores_explicit_encoding () =
  iter_bodyless (fun name status ->
      let chunked = Response.make ~status ~encoding:Transfer.Chunked () in
      check_encoding
        (name ^ " drops an explicit chunked encoding")
        Transfer.Unknown chunked;
      check_no_framing_headers (name ^ " (chunked)") chunked;
      let fixed = Response.make ~status ~encoding:(Transfer.Fixed 0L) () in
      check_encoding
        (name ^ " drops an explicit fixed encoding")
        Transfer.Unknown fixed;
      check_no_framing_headers (name ^ " (fixed)") fixed)

let t_has_body =
  Alcotest.testable
    (fun fmt -> function
      | `No -> Format.pp_print_string fmt "`No"
      | `Unknown -> Format.pp_print_string fmt "`Unknown"
      | `Yes -> Format.pp_print_string fmt "`Yes")
    ( = )

let bodyless_has_no_body () =
  iter_bodyless (fun name status ->
      Alcotest.check t_has_body (name ^ " has no body") `No
        (Response.has_body (Response.make ~status ())))

let write_response r =
  let buf = Buffer.create 128 in
  Response_io.write ~flush:false (fun _ -> ()) r buf;
  Buffer.contents buf

let write_chunked_response () =
  Alcotest.(check string)
    "a 200 response is framed as chunked"
    "HTTP/1.1 200 OK\r\ntransfer-encoding: chunked\r\n\r\n0\r\n\r\n"
    (write_response (Response.make ()))

let write_switching_protocols () =
  let r =
    Response.make ~status:`Switching_protocols
      ~headers:
        (Header.of_list [ ("upgrade", "websocket"); ("connection", "Upgrade") ])
      ()
  in
  Alcotest.(check string)
    "a 101 response is written without any framing"
    "HTTP/1.1 101 Switching Protocols\r\n\
     upgrade: websocket\r\n\
     connection: Upgrade\r\n\
     \r\n"
    (write_response r)

let write_no_content () =
  Alcotest.(check string)
    "a 204 response is written without any framing"
    "HTTP/1.1 204 No Content\r\n\r\n"
    (write_response (Response.make ~status:`No_content ()))

let write_not_modified () =
  Alcotest.(check string)
    "a 304 response is written without any framing"
    "HTTP/1.1 304 Not Modified\r\n\r\n"
    (write_response (Response.make ~status:`Not_modified ()))

let read_response response =
  Response_io.read (String_io.open_in response)

let malformed_status_is_invalid () =
  List.iter
    (fun status ->
      match read_response ("HTTP/1.1 " ^ status ^ " Bad\r\n\r\n") with
      | `Invalid _ -> ()
      | `Eof -> Alcotest.fail ("unexpected EOF for status " ^ status)
      | `Ok _ -> Alcotest.fail ("accepted malformed status " ^ status))
    [ "BAD"; "20"; "2000"; "2O0"; "+20" ]

let malformed_headers_are_invalid () =
  List.iter
    (fun response ->
      match read_response response with
      | `Invalid _ -> ()
      | `Eof -> Alcotest.fail "unexpected EOF"
      | `Ok _ -> Alcotest.fail "accepted malformed response headers")
    [
      "HTTP/1.1 200 OK\r\nNo-Colon\r\nContent-Length: 0\r\n\r\n";
      "HTTP/1.1 200 OK\r\nBad Name: value\r\n\r\n";
      "HTTP/1.1 200 OK\r\nX-Test: a\000b\r\n\r\n";
      "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n";
      "HTTP/1.1 200 OK\r\nContent-Length: 0\n\n";
    ]

let malformed_framing_is_invalid () =
  List.iter
    (fun response ->
      match read_response response with
      | `Invalid _ -> ()
      | `Eof -> Alcotest.fail "unexpected EOF"
      | `Ok _ -> Alcotest.fail "accepted malformed response framing")
    [
      "HTTP/1.1 200 OK\r\nContent-Length: -1\r\n\r\n";
      "HTTP/1.1 200 OK\r\nContent-Length: 1\r\nContent-Length: 2\r\n\r\n";
      "HTTP/1.1 200 OK\r\nTransfer-Encoding: gzip\r\n\r\n";
      "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\
       Content-Length: 1\r\n\r\n";
    ]

let invalid_outbound_framing () =
  List.iter
    (fun headers ->
      let response : Cohttp.Response.t =
        { headers = Header.of_list headers; version = `HTTP_1_1; status = `OK }
      in
      let output = Buffer.create 128 in
      match Response_io.write_header response output with
      | exception Invalid_argument _ ->
          Alcotest.(check int) "nothing was written" 0 (Buffer.length output)
      | () -> Alcotest.fail "serialized invalid response framing")
    [
      [ ("content-length", "-1") ];
      [ ("transfer-encoding", "gzip") ];
      [ ("transfer-encoding", "chunked"); ("content-length", "1") ];
    ]

let make_rejects_invalid_framing () =
  List.iter
    (fun (headers, status) ->
      let headers = Header.of_list headers in
      let rejected f =
        match f () with exception Invalid_argument _ -> true | _ -> false
      in
      Alcotest.(check bool) "make rejects malformed framing" true
        (rejected (fun () ->
             Cohttp.Response.make ~status ~headers () |> ignore));
      Alcotest.(check bool) "make ~encoding rejects malformed framing" true
        (rejected (fun () ->
             Cohttp.Response.make ~status ~encoding:Cohttp.Transfer.Chunked
               ~headers ()
             |> ignore)))
    [
      ([ ("content-length", "-1") ], `OK);
      ([ ("transfer-encoding", "gzip") ], `OK);
      ([ ("transfer-encoding", "chunked"); ("content-length", "1") ], `OK);
      ([ ("content-length", "-1") ], `No_content);
    ]

let () =
  Alcotest.run "test_response"
    [
      ( "Encoding",
        [
          ("default is chunked", `Quick, default_encoding_is_chunked);
          ("explicit encoding", `Quick, explicit_encoding_is_used);
          ("from headers", `Quick, encoding_from_headers);
        ] );
      ( "Bodyless statuses",
        [
          ("no encoding by default", `Quick, bodyless_has_no_encoding);
          ( "explicit encoding ignored",
            `Quick,
            bodyless_ignores_explicit_encoding );
          ("no body", `Quick, bodyless_has_no_body);
        ] );
      ( "Serialization",
        [
          ("chunked", `Quick, write_chunked_response);
          ("101 Switching Protocols", `Quick, write_switching_protocols);
          ("204 No Content", `Quick, write_no_content);
          ("304 Not Modified", `Quick, write_not_modified);
        ] );
      ( "Parsing",
        [
          ("malformed status", `Quick, malformed_status_is_invalid);
          ("malformed headers", `Quick, malformed_headers_are_invalid);
          ("malformed framing", `Quick, malformed_framing_is_invalid);
          ( "reject invalid outbound framing",
            `Quick,
            invalid_outbound_framing );
          ( "make rejects invalid framing",
            `Quick,
            make_rejects_invalid_framing );
        ] );
    ]
