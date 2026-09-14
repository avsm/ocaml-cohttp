module Sink = struct
  type _ t = String : string t | Discard : unit t

  let string = String
  let discard = Discard
end

module Error = struct
  type t = Curl.curlCode

  let create x = x

  let is_timeout (t : t) =
    match t with Curl.CURLE_OPERATION_TIMEOUTED -> true | _ -> false

  let message t = Curl.strerror t
end

module Source = struct
  type t = Empty | String of string

  let empty = Empty
  let string s = String s

  let to_curl_callback t =
    match t with
    | Empty -> fun _ -> ""
    | String s ->
        let len = String.length s in
        let pos = ref 0 in
        fun max_asked ->
          if !pos >= len then ""
          else
            let chunk_len = min (len - !pos) max_asked in
            let res = String.sub s !pos chunk_len in
            pos := !pos + chunk_len;
            res
end

module Response_headers = struct
  type state =
    | Awaiting_status
    | Reading_headers of {
        version : Http.Version.t;
        status : Http.Status.t;
        headers : (string * string) list;
      }
    | Complete
    | Failed

  type t = {
    mutable state : state;
    on_response : Http.Response.t -> unit;
  }

  let create ~on_response = { state = Awaiting_status; on_response }

  let strip_crlf line =
    let length = String.length line in
    if length >= 2 && line.[length - 2] = '\r' && line.[length - 1] = '\n'
    then Some (String.sub line 0 (length - 2))
    else None

  let trim_ows value =
    let is_ows = function ' ' | '\t' -> true | _ -> false in
    let length = String.length value in
    let rec left i =
      if i < length && is_ows value.[i] then left (i + 1) else i
    in
    let rec right i = if i >= 0 && is_ows value.[i] then right (i - 1) else i in
    let first = left 0 in
    let last = right (length - 1) in
    if last < first then "" else String.sub value first (last - first + 1)

  let parse_status_line line =
    match String.split_on_char ' ' line with
    | version :: code :: _
      when Http.Private.Syntax.is_field_value line
           && String.length version > 5
           && String.sub version 0 5 = "HTTP/"
           && String.length code = 3 -> (
        match int_of_string_opt code with
        | Some code when code >= 100 && code <= 999 ->
            Some (Http.Version.of_string version, Http.Status.of_int code)
        | _ -> None)
    | _ -> None

  let parse_header line =
    match Stringext.cut line ~on:":" with
    | None -> None
    | Some (name, value) ->
        let value = trim_ows value in
        if
          Http.Private.Syntax.is_field_name name
          && Http.Private.Syntax.is_field_value value
        then Some (name, value)
        else None

  let feed t line =
    match (t.state, strip_crlf line) with
    | Failed, _ -> false
    | _, None -> false
    | Complete, Some "" -> true
    | Complete, Some line -> Option.is_some (parse_header line)
    | Awaiting_status, Some line -> (
        match parse_status_line line with
        | None -> false
        | Some (version, status) ->
            t.state <- Reading_headers { version; status; headers = [] };
            true)
    | Reading_headers { version; status; headers }, Some "" ->
        let status_code = Http.Status.to_int status in
        if status_code >= 100 && status_code < 200 && status_code <> 101 then
          t.state <- Awaiting_status
        else (
          t.state <- Complete;
          let headers = Http.Header.of_list_rev headers in
          t.on_response (Http.Response.make ~version ~status ~headers ()));
        true
    | Reading_headers ({ headers; _ } as response), Some line -> (
        match parse_header line with
        | None -> false
        | Some header ->
            t.state <-
              Reading_headers { response with headers = header :: headers };
            true)

  let callback t line =
    let accepted =
      try feed t line with _ -> false
    in
    if accepted then String.length line
    else (
      t.state <- Failed;
      0)
end

module Request = struct
  type 'a t = {
    curl : Curl.t;
    body : 'a Sink.t;
    mutable body_buffer : Buffer.t option;
  }

  let curl t = t.curl

  let body (type a) (t : a t) : a =
    match t.body with
    | Discard ->
        assert (t.body_buffer = None);
        ()
    | String ->
        let res =
          Buffer.contents
            (match t.body_buffer with None -> assert false | Some s -> s)
        in
        t.body_buffer <- None;
        res

  let create (type a) ?timeout_ms ?headers method_ ~uri ~(input : Source.t)
      ~(output : a Sink.t) ~on_response : a t =
    let method_name = Http.Method.to_string method_ in
    if not (Http.Private.Syntax.is_method method_name) then
      invalid_arg "Cohttp_curl.Request.create: invalid HTTP method";
    let scheme =
      match String.index_opt uri ':' with
      | None -> ""
      | Some separator ->
          String.sub uri 0 separator |> String.lowercase_ascii
    in
    if scheme <> "http" && scheme <> "https" then
      invalid_arg "Cohttp_curl.Request.create: URL must use HTTP or HTTPS";
    let headers = Option.map Http.Header.to_frames headers in
    let response_body = ref None in
    let h = Curl.init () in
    let http_protocols = [ Curl.CURLPROTO_HTTP; Curl.CURLPROTO_HTTPS ] in
    Curl.setopt h (CURLOPT_PROTOCOLS http_protocols);
    Curl.setopt h (CURLOPT_REDIR_PROTOCOLS http_protocols);
    Curl.setopt h (CURLOPT_URL uri);
    Curl.setopt h (CURLOPT_CUSTOMREQUEST method_name);
    let () =
      match headers with
      | None -> ()
      | Some headers -> Curl.setopt h (CURLOPT_HTTPHEADER headers)
    in
    let response_headers = Response_headers.create ~on_response in
    Curl.setopt h
      (CURLOPT_HEADERFUNCTION (Response_headers.callback response_headers));
    Curl.setopt h (CURLOPT_READFUNCTION (Source.to_curl_callback input));
    Curl.setopt h
      (CURLOPT_WRITEFUNCTION
         (match output with
         | Discard -> fun s -> String.length s
         | String ->
             let buf = Buffer.create 128 in
             response_body := Some buf;
             fun s ->
               Buffer.add_string buf s;
               String.length s));
    (match timeout_ms with
    | None -> ()
    | Some tms -> Curl.setopt h (CURLOPT_TIMEOUTMS tms));
    { curl = h; body = output; body_buffer = !response_body }
end

module Private = struct
  module Error = Error
  module Response_headers = Response_headers
  module Sink = Sink
  module Source = Source
  module Request = Request
end
