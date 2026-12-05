open Lwt.Infix

(* Sends [req] as one JSON line and parses the one-line reply with
   [of_yojson]. *)
let request ~to_yojson ~of_yojson server_addr req =
  Lwt_io.with_connection server_addr (fun (ic, oc) ->
      Lwt_io.write_line oc (Yojson.Safe.to_string (to_yojson req)) >>= fun () ->
      Lwt_io.flush oc >>= fun () ->
      Lwt_io.read_line_opt ic >|= function
      | None -> Error "did not receive response"
      | Some resp -> (
          try of_yojson (Yojson.Safe.from_string resp)
          with Yojson.Json_error msg -> Error ("bad json: " ^ msg)))

let fetch_pid ip server_addr : (Comms.get_pid_son, string) result Lwt.t =
  request ~to_yojson:Comms.est_ip_son_to_yojson
    ~of_yojson:Comms.get_pid_son_of_yojson server_addr { Comms.my_ip = ip }

let send_move pid card server_addr : (Comms.play_resp_son, string) result Lwt.t
    =
  request ~to_yojson:Comms.play_card_son_to_yojson
    ~of_yojson:Comms.play_resp_son_of_yojson server_addr
    { Comms.me = pid; card }

let fetch_state pid server_addr : (Comms.state_son, string) result Lwt.t =
  request ~to_yojson:Comms.req_son_to_yojson
    ~of_yojson:Comms.state_son_of_yojson server_addr { Comms.player_id = pid }

let get_move () : string Lwt.t =
  Lwt.return (Card.string_of_card (Cli.get_card None))

(* Keeps prompting until the server accepts a move. *)
let rec play_turn pid server_addr =
  get_move () >>= fun move ->
  send_move pid move server_addr >>= function
  | Ok { Comms.code = 200; _ } -> Lwt.return_unit
  | Ok { Comms.message; _ } ->
      View.print_error (Printf.sprintf "Illegal move: %s" message);
      play_turn pid server_addr
  | Error msg ->
      View.print_error (Printf.sprintf "Could not send move: %s" msg);
      play_turn pid server_addr

let rec loop pid server_addr game_over =
  if !game_over then Lwt.return_unit
  else
    Lwt_unix.sleep 1.0 >>= fun () ->
    Lwt.catch
      (fun () ->
        fetch_state pid server_addr >>= function
        | Ok state when not state.Comms.game_started ->
            Lwt_io.printl "Waiting for other players..."
        | Ok state ->
            if state.Comms.round_over then View.print_end_round state
            else View.print_game_state state pid;
            if state.Comms.game_over then begin
              game_over := true;
              Lwt.return_unit
            end
            else if
              (not state.Comms.round_over) && state.Comms.current_player = pid
            then play_turn pid server_addr
            else Lwt.return_unit
        | Error msg ->
            View.print_error (Printf.sprintf "Bad response: %s" msg);
            Lwt.return_unit)
      (fun exn ->
        View.print_error
          (Printf.sprintf "Request failed: %s" (Printexc.to_string exn));
        Lwt.return_unit)
    >>= fun () -> loop pid server_addr game_over

let run my_ip server_ip =
  let server_addr = Unix.ADDR_INET (Unix.inet_addr_of_string server_ip, 8080) in
  let game_over = ref false in
  Lwt_main.run
    (Lwt.catch
       (fun () ->
         fetch_pid my_ip server_addr >>= function
         | Ok { Comms.your_id = pid } ->
             Lwt_io.printlf "Joined as player %d" pid >>= fun () ->
             loop pid server_addr game_over
         | Error msg -> Lwt_io.eprintlf "Could not get player id: %s" msg)
       (fun exn ->
         Lwt_io.eprintlf "Could not connect: %s" (Printexc.to_string exn)))
