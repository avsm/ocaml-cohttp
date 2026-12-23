(*{{{ Copyright (c) 2014 Andy Ray <andy.ray@ujamjar.com>
 * Copyright (c) 2012-2013 Anil Madhavapeddy <anil@recoil.org>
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

(** {1 HTTP client for JavaScript using XMLHttpRequest.}

    The {!Logs} source name for this module's logger is ["cohttp.lwt.jsoo"]. To
    log the current warnings using the browser's console log, you can write a
    custom reporter or use:

    {[
    let reporter = Logs_browser.console_reporter () in
    Logs.set_reporter reporter
    ]} *)

(** Configuration parameters for the XmlHttpRequest engines *)
module type Params = sig
  val chunked_response : bool
  (** Should the response body data be chunked? *)

  val chunk_size : int
  (** Size of chunks. It must be positive when [chunked_response] is [true]. *)

  val convert_body_string : Js_of_ocaml.Js.js_string Js_of_ocaml.Js.t -> string
  (** JavaScript string to OCaml conversion. [Js.to_bytestring] or
      [Js.to_string] *)

  val with_credentials : bool
  (** Whether withCredentials property of XHR is set. *)
end

(** Build an asynchronous engine with chunked/unchucked response data treated as
    raw bytes or UTF. A request that completes with status zero fails with
    [Failure].

    @raise Invalid_argument
      if [chunked_response] is [true] and [chunk_size] is not positive. *)
module Make_client_async (_ : Params) : Cohttp_lwt.S.Client

(** Build a synchronous engine with chunked/unchucked response data treated as
    raw bytes or UTF. A request that completes with status zero fails with
    [Failure].

    @raise Invalid_argument
      if [chunked_response] is [true] and [chunk_size] is not positive. *)
module Make_client_sync (_ : Params) : Cohttp_lwt.S.Client

module Client : Cohttp_lwt.S.Client
(** Asynchronous XHR with 128 KiB chunks and credentials disabled. Binary
    responses preserve the original bytes. The [responseText] fallback encodes
    JavaScript text as UTF-8. *)

module Client_sync : Cohttp_lwt.S.Client
(** Synchronous XHR with the same conversion policy as [Client], returning the
    whole body at once. *)
