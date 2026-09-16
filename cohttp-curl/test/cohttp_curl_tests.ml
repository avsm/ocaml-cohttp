module Curl_client = Cohttp_curl.Private

let check condition message = if not condition then failwith message

let check_equal_int expected actual message =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %d, got %d" message expected actual)

let send parser line =
  check_equal_int (String.length line)
    (Curl_client.Response_headers.callback parser line)
    ("header callback rejected " ^ String.escaped line)

let test_interim_response () =
  let responses = ref [] in
  let parser =
    Curl_client.Response_headers.create ~on_response:(fun response ->
        responses := response :: !responses)
  in
  send parser "HTTP/1.1 100 Continue\r\n";
  send parser "X-Interim: discard-me\r\n";
  send parser "\r\n";
  send parser "HTTP/1.1 200 OK\r\n";
  send parser "X-Final: keep-me\r\n";
  send parser "\r\n";
  match !responses with
  | [ response ] ->
      check_equal_int 200
        (Http.Response.status response |> Http.Status.to_int)
        "final status";
      check
        (Http.Header.get (Http.Response.headers response) "X-Interim" = None)
        "interim headers leaked into the final response";
      check
        (Http.Header.get (Http.Response.headers response) "X-Final"
        = Some "keep-me")
        "final response header is missing"
  | responses ->
      failwith
        (Printf.sprintf "expected one final response, got %d"
           (List.length responses))

let test_switching_protocols_response () =
  let response = ref None in
  let parser =
    Curl_client.Response_headers.create ~on_response:(fun value ->
        response := Some value)
  in
  send parser "HTTP/1.1 101 Switching Protocols\r\n";
  send parser "Upgrade: websocket\r\n";
  send parser "\r\n";
  match !response with
  | Some response ->
      check_equal_int 101
        (Http.Response.status response |> Http.Status.to_int)
        "switching-protocols status"
  | None -> failwith "101 response was mistaken for an interim response"

let test_malformed_response_headers () =
  List.iter
    (fun line ->
      let parser =
        Curl_client.Response_headers.create ~on_response:(fun _ ->
            failwith "malformed response was delivered")
      in
      send parser "HTTP/1.1 200 OK\r\n";
      check_equal_int 0
        (Curl_client.Response_headers.callback parser line)
        ("malformed header did not abort: " ^ String.escaped line);
      check_equal_int 0
        (Curl_client.Response_headers.callback parser "\r\n")
        "failed parser accepted more input")
    [
      " continuation\r\n";
      "Bad Name: value\r\n";
      "Missing-Colon\r\n";
      "X-Test: value\rInjected: yes\r\n";
    ]

let make_request ?headers method_ uri =
  Curl_client.Request.create ?headers method_ ~uri
    ~input:Curl_client.Source.empty ~output:Curl_client.Sink.discard
    ~on_response:(fun _ -> ())

let rejected f =
  match f () with
  | exception Invalid_argument _ -> true
  | request ->
      Curl.cleanup (Curl_client.Request.curl request);
      false

let test_request_validation () =
  check
    (rejected (fun () ->
         make_request (`Other "GET\r\nInjected: yes") "https://example.com"))
    "custom method injection was accepted";
  List.iter
    (fun headers ->
      check
        (rejected (fun () ->
             let headers = Http.Header.of_list headers in
             make_request ~headers `GET "https://example.com"))
        "invalid request header was accepted")
    [
      [ ("Bad Name", "value") ];
      [ ("X-Test", "value\r\nInjected: yes") ];
    ];
  List.iter
    (fun uri ->
      check (rejected (fun () -> make_request `GET uri))
        ("disallowed URL scheme was accepted: " ^ uri))
    [ "file:///etc/passwd"; "ftp://example.com/file"; "data:text/plain,hello" ];
  let request = make_request `GET "HTTP://example.com" in
  Curl.cleanup (Curl_client.Request.curl request)

let () =
  test_interim_response ();
  test_switching_protocols_response ();
  test_malformed_response_headers ();
  test_request_validation ()
