open Core
open Advent

type action =
  | BeginShift of int
  | FallAsleep
  | WakeUp

type record =
  { time_m : int
  ; time : string
  ; date : string
  ; action : action
  }

type guard =
  { id : int
  ; records : record list
  ; total_sleep : int
  }

type state =
  | Awake
  | Asleep of int

module IntMap = Map.Make (Int)

let print_guard (g : guard) : unit =
  let total_sleep = g.total_sleep in
  let id = g.id in
  let _sleep_times =
    List.map g.records ~f:(fun r ->
      match r.action with
      | FallAsleep -> Printf.sprintf "Asleep at %s" r.time
      | WakeUp -> Printf.sprintf "Wakes up at %s" r.time
      | BeginShift _ -> Printf.sprintf "Guard %d begins shift at %s" id r.time)
  in
  Printf.printf "Guard %d has total sleep time of %d minutes:\n" id total_sleep
;;

let print_record (r : record) : unit =
  let action_str =
    match r.action with
    | BeginShift id -> Printf.sprintf "Guard %d begins shift" id
    | FallAsleep -> "falls asleep"
    | WakeUp -> "wakes up"
  in
  Printf.printf "[%s %s] %s\n" r.date r.time action_str
;;

let convert_date_time_m (string : string) : int =
  let date, time =
    match String.split ~on:' ' string with
    | [ date; time ] -> date, time
    | _ -> failwith "bad datetime"
  in
  let month, day =
    match String.split ~on:'-' date with
    | [ _; m; d ] -> int_of_string m, int_of_string d
    | _ -> failwith "bad date"
  in
  let hour, minute =
    match String.split ~on:':' time with
    | [ h; m ] -> int_of_string h, int_of_string m
    | _ -> failwith "bad time"
  in
  (month * 43800) + (day * 1440) + (hour * 60) + minute
;;

let parse_record (line : string) : record =
  let date_time_section = String.sub line ~pos:1 ~len:16 in
  let action_section = String.sub line ~pos:19 ~len:(String.length line - 19) in
  let time, date =
    match String.split ~on:' ' date_time_section with
    | [ date; time ] -> time, date
    | _ -> failwith "bad datetime format"
  in
  let action =
    match String.split ~on:' ' action_section with
    | [ "Guard"; id; "begins"; "shift" ] ->
      BeginShift (int_of_string (String.drop_prefix id 1))
    | [ "falls"; "asleep" ] -> FallAsleep
    | [ "wakes"; "up" ] -> WakeUp
    | _ -> failwith "unknown action"
  in
  let time_m = convert_date_time_m date_time_section in
  { time_m; time; date; action }
;;

let gen_guard_map (records : record list) : guard IntMap.t =
  let rec aux
            (records : record list)
            (guard_id : int)
            (state : state)
            (guards_map : guard IntMap.t)
    =
    match records with
    | [] -> Map.map guards_map ~f:(fun g -> { g with records = List.rev g.records })
    | r :: rest ->
      (match r.action with
       | BeginShift id ->
         let new_map =
           Map.update guards_map id ~f:(function
             | None -> { id; records = [ r ]; total_sleep = 0 }
             | Some g -> { g with records = g.records @ [ r ] })
         in
         aux rest id state new_map
       | FallAsleep ->
         let new_map =
           Map.update guards_map guard_id ~f:(function
             | None -> failwith "sleep without guard"
             | Some g -> { g with records = g.records @ [ r ] })
         in
         aux rest guard_id (Asleep r.time_m) new_map
       | WakeUp ->
         let new_map =
           Map.update guards_map guard_id ~f:(function
             | None -> failwith "wake without guard"
             | Some g ->
               let stime =
                 match state with
                 | Asleep t -> t
                 | Awake -> failwith "cannot calculate sleep time when awake"
               in
               let new_sleep = g.total_sleep + (r.time_m - stime) in
               { g with records = g.records @ [ r ]; total_sleep = new_sleep })
         in
         aux rest guard_id Awake new_map)
  in
  aux records 0 Awake IntMap.empty
;;

let () =
  let lines = read_lines "./inputs/2018/d04/test.txt" in
  let records =
    List.map lines ~f:parse_record
    |> List.sort ~compare:(fun r1 r2 -> Int.compare r1.time_m r2.time_m)
  in
  let guards_map : guard IntMap.t = gen_guard_map records in
  List.iter (Map.to_alist guards_map) ~f:(fun (_, guard) -> print_guard guard);
  let res = 1 in
  let res2 = 1 in
  Printf.printf "\nPart 1: %i\nPart 2: %i\n" res res2
;;
