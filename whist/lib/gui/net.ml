open Js_of_ocaml
open Whist

(** [post body] POSTs [body] to the same-origin [/rpc] endpoint and returns the
    response text, or an error message if the request failed or the server
    answered with a non-200 status. *)
let post (body : string) : (string, string) result Lwt.t =
  let req = XmlHttpRequest.create () in
  let t, w = Lwt.task () in
  let finished = ref false in
  req##_open (Js.string "POST") (Js.string "/rpc") Js._true;
  req##setRequestHeader (Js.string "Content-Type") (Js.string "text/plain");
  req##.onreadystatechange :=
    Js.wrap_callback (fun _ ->
        if req##.readyState = XmlHttpRequest.DONE && not !finished then begin
          finished := true;
          let text =
            Js.Opt.case req##.responseText (fun () -> "") Js.to_string
          in
          if req##.status = 200 then Lwt.wakeup w (Ok text)
          else if req##.status = 0 then Lwt.wakeup w (Error "server unreachable")
          else Lwt.wakeup w (Error text)
        end);
  req##send (Js.some (Js.string body));
  t

let rpc ~to_yojson ~of_yojson msg =
  let open Lwt.Infix in
  post (Yojson.Safe.to_string (to_yojson msg)) >|= function
  | Error e -> Error e
  | Ok text -> (
      try of_yojson (Yojson.Safe.from_string text)
      with Yojson.Json_error m -> Error ("bad json: " ^ m))

let fetch_pid name =
  rpc ~to_yojson:Comms.join_son_to_yojson
    ~of_yojson:Comms.get_pid_son_of_yojson
    { Comms.name }

let fetch_state pid =
  rpc ~to_yojson:Comms.req_son_to_yojson ~of_yojson:Comms.state_son_of_yojson
    { Comms.player_id = pid }

let fetch_lobby () =
  rpc ~to_yojson:Comms.peek_son_to_yojson ~of_yojson:Comms.state_son_of_yojson
    { Comms.peek = true }

let leave pid =
  rpc ~to_yojson:Comms.leave_son_to_yojson
    ~of_yojson:Comms.play_resp_son_of_yojson
    { Comms.leaving = pid }

let set_bot_mode pid smart_bots =
  rpc ~to_yojson:Comms.bot_mode_son_to_yojson
    ~of_yojson:Comms.play_resp_son_of_yojson
    { Comms.me = pid; smart_bots }

let send_move pid card =
  rpc ~to_yojson:Comms.play_card_son_to_yojson
    ~of_yojson:Comms.play_resp_son_of_yojson
    { Comms.me = pid; card }