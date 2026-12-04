open Lwt.Infix

let fetch_pid ip server_addr : (Comms.get_pid_son, string) result Lwt.t =
  Lwt_io.with_connection server_addr (fun (ic, oc) ->
      let req : Comms.est_ip_son = { my_ip = ip } in
      let line = Yojson.Safe.to_string (Comms.est_ip_son_to_yojson req) in
      Lwt_io.write_line oc line >>= fun () ->
      Lwt_io.flush oc >>= fun () ->
      Lwt_io.read_line_opt ic >|= function
      | None -> Error "miao did not receive response"
      | Some resp -> (
          try Comms.get_pid_son_of_yojson (Yojson.Safe.from_string resp)
          with Yojson.Json_error msg -> Error ("bad json: " ^ msg)))

let send_move pid card server_addr : (Comms.play_resp_son, string) result Lwt.t =
  Lwt_io.with_connection server_addr (fun (ic, oc) ->
    let req : Comms.play_card_son = { me = pid; card } in
    Lwt_io.write_line oc
      (Yojson.Safe.to_string (Comms.play_card_son_to_yojson req)) >>= fun () ->
    Lwt_io.flush oc >>= fun () ->
    Lwt_io.read_line_opt ic >|= function
    | None -> Error "did not receive response"
    | Some resp ->
      (try Comms.play_resp_son_of_yojson (Yojson.Safe.from_string resp)
       with Yojson.Json_error msg -> Error ("bad json: " ^ msg)))

let fetch_state pid server_addr : (Comms.state_son, string) result Lwt.t =
  Lwt_io.with_connection server_addr (fun (ic, oc) ->
      let req : Comms.req_son = { player_id = pid } in
      let line = Yojson.Safe.to_string (Comms.req_son_to_yojson req) in
      Lwt_io.write_line oc line >>= fun () ->
      Lwt_io.flush oc >>= fun () ->
      Lwt_io.read_line_opt ic >|= function
      | None -> Error "did not receive response"
      | Some resp -> (
          try Comms.state_son_of_yojson (Yojson.Safe.from_string resp)
          with Yojson.Json_error msg -> Error ("bad json: " ^ msg)))

let get_move _ = Cli.get_card None

let get_move () =
  Lwt_io.printl "Your move (enter a card):" >>= fun () ->
  Lwt_io.read_line Lwt_io.stdin

(* Keeps prompting until the server accepts a move. *)
(* let rec play_turn pid server_addr =
  get_move () >>= fun move ->
  send_move pid move server_addr >>= function
  | Ok { Comms.code = 200; _ } -> Lwt.return_unit
  | Ok { Comms.message; _ } ->
    Lwt_io.printlf "Illegal move: %s" message >>= fun () ->
    play_turn pid server_addr
  | Error msg ->
    Lwt_io.eprintlf "Could not send move: %s" msg >>= fun () ->
    play_turn pid server_addr *)

let send_move pid card server_addr : (Comms.play_resp_son, string) result Lwt.t =
  Lwt_io.with_connection server_addr (fun (ic, oc) ->
    let req : Comms.play_card_son = { me = pid; card } in
    Lwt_io.write_line oc
      (Yojson.Safe.to_string (Comms.play_card_son_to_yojson req)) >>= fun () ->
    Lwt_io.flush oc >>= fun () ->
    Lwt_io.read_line_opt ic >|= function
    | None -> Error "did not receive response"
    | Some resp ->
      (try Comms.play_resp_son_of_yojson (Yojson.Safe.from_string resp)
       with Yojson.Json_error msg -> Error ("bad json: " ^ msg)))

(* Keeps prompting until the server accepts a move. *)
let rec play_turn pid server_addr =
  get_move () >>= fun move ->
  send_move pid move server_addr >>= function
  | Ok { Comms.code = 200; _ } -> Lwt.return_unit
  | Ok { Comms.message; _ } ->
    Lwt_io.printlf "Illegal move: %s" message >>= fun () ->
    play_turn pid server_addr
  | Error msg ->
    Lwt_io.eprintlf "Could not send move: %s" msg >>= fun () ->
    play_turn pid server_addr

(* let rec loop pid server_addr game_over =
  if !game_over then Lwt.return_unit
  else
    Lwt_unix.sleep 1.0 >>= fun () ->
    Lwt.catch
      (fun () ->
        fetch_state pid server_addr >>= function
        | Ok state when not state.Comms.game_started ->
          Lwt_io.printl "Waiting for other players..."
        | Ok state ->
          View.print_game_state state pid;
          if state.Comms.game_over then begin
            game_over := true;
            Lwt.return_unit
          end
          else if state.Comms.current_player = pid then
            play_turn pid server_addr
          else Lwt.return_unit
        | Error msg -> Lwt_io.eprintlf "Bad response: %s" msg)
      (fun exn ->
        Lwt_io.eprintlf "Request failed: %s" (Printexc.to_string exn))
    >>= fun () ->
    loop pid server_addr game_over *)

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
          if state.Comms.round_over then
            View.print_end_round state
          else
            View.print_game_state state pid;
          if state.Comms.game_over then begin
            game_over := true;
            Lwt.return_unit
          end
          else if (not state.Comms.round_over)
               && state.Comms.current_player = pid then
            play_turn pid server_addr
          else Lwt.return_unit
        | Error msg -> Lwt_io.eprintlf "Bad response: %s" msg)
      (fun exn ->
        Lwt_io.eprintlf "Request failed: %s" (Printexc.to_string exn))
    >>= fun () ->
    loop pid server_addr game_over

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
