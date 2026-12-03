open Notty
open Notty.Infix

type chart_data = {
  name : string;
  expression : Expr.t;
  chart_type : Chart.t;
  points : float array;
  start : int;
  count : int;
  colour : A.color;
}

type data_source =
  | File of string
  | Command of string

type app_state = {
  data_source : data_source;
  refresh_interval : float;
  charts : chart_data array;
  last_error : string option;
}

(* Execute a command and parse its output *)
let execute_command command =
  try
    let ic = Unix.open_process_in command in
    let result =
      try
        (* Read all output and split on whitespace *)
        let rec read_all_content acc =
          try
            let line = input_line ic in
            read_all_content (line :: acc)
          with
          | End_of_file -> acc
        in
        let content = read_all_content [] in
        let values = Expr.parse_numeric_values content in
        let exit_code = Unix.close_process_in ic in
        match exit_code with
        | Unix.WEXITED 0 -> if Array.length values > 0 then Ok values else Error "No numeric data found in command output"
        | Unix.WEXITED n -> Error (Printf.sprintf "Command exited with code %d" n)
        | Unix.WSIGNALED n -> Error (Printf.sprintf "Command killed by signal %d" n)
        | Unix.WSTOPPED n -> Error (Printf.sprintf "Command stopped by signal %d" n)
      with
      | End_of_file ->
          let _ = Unix.close_process_in ic in
          Error "Command produced no output"
      | exn ->
          let _ = Unix.close_process_in ic in
          Error ("Error reading command output: " ^ Printexc.to_string exn)
    in
    result
  with
  | exn -> Error ("Error executing command: " ^ Printexc.to_string exn)

(* Read and parse the input file *)
let read_file_data file_path =
  try
    let lines = In_channel.with_open_text file_path @@ fun ic -> In_channel.input_lines ic in
    let lines = List.filter (fun s -> String.trim s <> "") lines in
    if List.is_empty lines then Error "File is empty" else Ok (Expr.parse_numeric_values lines)
  with
  | Sys_error msg -> Error ("Cannot open file: " ^ msg)
  | exn -> Error ("File system error: " ^ Printexc.to_string exn)

(* Read data from either file or command *)
let read_data data_source =
  match data_source with
  | File file_path -> read_file_data file_path
  | Command command -> execute_command command

(* Extract values from circular buffer using Array.blit, keeping newest data *)
let extract_chart_values chart max_count =
  let extract_count = min chart.count max_count in
  if extract_count = 0 then [||]
  else
    let result = Array.create_float extract_count in
    let capacity = Array.length chart.points in
    (* Skip oldest data and start from newer data *)
    let skip_count = chart.count - extract_count in
    let extract_start = (chart.start + skip_count) mod capacity in
    let extract_end = (extract_start + extract_count) mod capacity in

    (if extract_start < extract_end then
       (* No wrap: single blit *)
       Array.blit chart.points extract_start result 0 extract_count
     else
       (* Wrapped: two blits *)
       let first_part = capacity - extract_start in
       let second_part = extract_count - first_part in
       Array.blit chart.points extract_start result 0 first_part;
       if second_part > 0 then Array.blit chart.points 0 result first_part second_part);
    result

(* Add a new data point to a chart using circular buffer *)
let add_data_point chart value =
  let capacity = Array.length chart.points in
  if chart.count < capacity then (
    (* Buffer not full - add at end *)
    let pos = (chart.start + chart.count) mod capacity in
    chart.points.(pos) <- value;
    { chart with count = chart.count + 1 })
  else
    (* Buffer full - overwrite oldest and advance start *)
    let pos = chart.start in
    chart.points.(pos) <- value;
    { chart with start = (chart.start + 1) mod capacity }

(* Initialize charts based on first data reading and chart specs.
   Returns the reading as well, so the caller can seed the first frame with it
   rather than reading the data source a second time. *)
let initialize_charts data_source chart_specs =
  match read_data data_source with
  | Ok values ->
      let charts =
        if List.length chart_specs = 0 then
          (* Default: one chart per column in first row *)
          let first_row = if Array.length values > 0 then values.(0) else [||] in
          Array.mapi
            (fun i _ ->
              {
                name = Printf.sprintf "Value %d" i;
                expression = Expr.ValueRowCol (0, i);
                chart_type = Chart.Value;
                points = [||];
                start = 0;
                count = 0;
                colour = Style.chart_colours.(i mod Array.length Style.chart_colours);
              })
            first_row
        else
          (* Custom chart specifications *)
          Array.of_list
            (List.mapi
               (fun i (spec, chart_type) ->
                 let label_opt, expr = Expr.parse_chart_spec spec in
                 let name =
                   match label_opt with
                   | Some label -> label
                   | None -> Printf.sprintf "Chart %d" (i + 1)
                 in
                 {
                   name;
                   expression = expr;
                   chart_type;
                   points = [||];
                   start = 0;
                   count = 0;
                   colour = Style.chart_colours.(i mod Array.length Style.chart_colours);
                 })
               chart_specs)
      in
      Ok (charts, values)
  | Error msg -> Error msg

(* Update all charts with new data *)
let update_charts charts new_rows chart_width =
  (* Each braille character can show 2 data points (left + right column) *)
  let histogram_width = 2 * max 10 (chart_width - 2) in
  let current_row = if Array.length new_rows > 0 then new_rows.(0) else [||] in
  Array.map
    (fun chart ->
      (* Resize buffer if terminal width changed, before adding the new point.
         Charts start with an empty buffer, so this also allocates it in time for
         the very first reading to be recorded rather than dropped. *)
      let sized_chart =
        if Array.length chart.points <> histogram_width then (
          let new_points = Array.create_float histogram_width in
          let extracted_data = extract_chart_values chart histogram_width in
          if Array.length extracted_data > 0 then Array.blit extracted_data 0 new_points 0 (Array.length extracted_data);
          { chart with points = new_points; start = 0; count = Array.length extracted_data })
        else chart
      in
      try
        let computed_value = Expr.eval sized_chart.expression current_row new_rows in
        add_data_point sized_chart computed_value
      with
      | _ -> sized_chart)
    charts

(* Create centered empty lines for charts with no data *)
let create_centered_empty_lines height attr message = List.init height (fun i -> if i = height / 2 then I.string attr message else I.string attr "")

(* Create a high-resolution Braille histogram using the histogram module *)
let create_braille_histogram values chart_type colour width height =
  match Array.length values with
  | 0 -> (0., 0., 0., I.vcat (create_centered_empty_lines height (Style.chart_content colour) "No data"))
  | 1 when chart_type = Chart.Counter -> (0., 0., 0., I.vcat (create_centered_empty_lines height (Style.chart_content colour) "Insufficient data"))
  | _ ->
      let display_values =
        match chart_type with
        | Chart.Value -> values
        | Chart.Counter ->
            let len = Array.length values in
            Array.init (len - 1) (fun i -> values.(i + 1) -. values.(i))
      in
      let min_val = Array.fold_left min display_values.(0) display_values in
      let max_val = Array.fold_left max display_values.(0) display_values in

      (* Normalize values to 0.0 - 1.0 range using pre-calculated min/max *)
      let range = max_val -. min_val in
      let normalized_values =
        if range > 0. then Array.map (fun value -> (value -. min_val) /. range) display_values else Array.make (Array.length display_values) 0.5
      in

      (* Generate Braille histogram directly from normalized array *)
      let histogram_lines = Histogram.generate_braille_histogram normalized_values width height in

      (* Create Notty image *)
      let image = I.vcat @@ List.map (fun line -> I.string (Style.chart_content colour) line) histogram_lines in
      (display_values.(Array.length display_values - 1), min_val, max_val, image)

(* Layout calculation for optimal chart arrangement *)
type layout = {
  cols : int;
  chart_width : int;
  chart_height : int;
}

let calculate_optimal_layout num_charts available_width available_height =
  if num_charts = 0 then { cols = 1; chart_width = available_width; chart_height = available_height }
  else
    (* Find layout that maximizes chart width while keeping reasonable height *)
    let rec try_layouts acc cols_to_try =
      match cols_to_try with
      | [] -> acc
      | cols :: rest ->
          let rows = (num_charts + cols - 1) / cols in
          let chart_width = available_width / cols in
          let chart_height = available_height / rows in

          if chart_width >= 20 && chart_height >= 3 then
            let layout = { cols; chart_width; chart_height } in
            let better_layout =
              match acc with
              | None -> Some layout
              | Some current ->
                  (* Prefer wider charts, but not at the expense of making them too short *)
                  if chart_width > current.chart_width && chart_height >= 6 then Some layout
                  else if chart_height > current.chart_height && current.chart_height < 6 then Some layout
                  else acc
            in
            try_layouts better_layout rest
          else try_layouts acc rest
    in
    match try_layouts None (List.init num_charts (fun i -> i + 1)) with
    | None -> { cols = 1; chart_width = available_width; chart_height = max 3 (available_height / num_charts) }
    | Some layout -> layout

(* Create a single chart panel *)
let create_chart_panel chart width height =
  let title_attr = Style.chart_title chart.colour in
  let border_attr = Style.chart_border chart.colour in
  let text_attr = Style.text in

  if chart.count = 0 then
    let title_text =
      let base_title = Printf.sprintf "+-- %s --+" chart.name in
      if String.length base_title <= width then base_title else if String.length chart.name + 8 <= width then base_title else String.sub base_title 0 width
    in
    let title = I.string title_attr title_text in

    let content = I.vcat (create_centered_empty_lines (height - 2) text_attr "Waiting for data...") in

    let bottom_line = String.make (width - 2) '-' |> Printf.sprintf "+%s+" in
    let bottom = I.string border_attr bottom_line in

    title <-> content <-> bottom
  else
    let values = extract_chart_values chart chart.count in
    (* Use most of the width for the histogram, with 1 column margin on each side *)
    let histogram_width = max 10 (width - 2) in
    (* Leave 1 column margin on each side *)
    let latest_val, min_val, max_val, histogram = create_braille_histogram values chart.chart_type chart.colour histogram_width (height - 2) in

    let title_text =
      let full_title = Printf.sprintf "+-- %s: %.2f | Min: %.2f | Max: %.2f --+" chart.name latest_val min_val max_val in
      if String.length full_title <= width then full_title
      else
        let short_title = Printf.sprintf "+-- %s: %.2f --+" chart.name latest_val in
        if String.length short_title <= width then short_title
        else
          let name_only = Printf.sprintf "+-- %s --+" chart.name in
          if String.length name_only <= width then name_only else String.sub name_only 0 width
    in
    let title = I.string title_attr title_text in
    (* height-2: title(1) + bottom(1) *)
    let chart_area = I.string text_attr " " <|> histogram in
    let bottom_line = String.make (width - 2) '-' |> Printf.sprintf "+%s+" in
    let bottom = I.string border_attr bottom_line in

    title <-> chart_area <-> bottom

(* Create the main UI *)
let render_ui state (term_width, term_height) =
  (* Header *)
  let title_text, subtitle_text =
    match state.data_source with
    | File file_path ->
        (Printf.sprintf "Terminal Plotter - %s" (Filename.basename file_path), Printf.sprintf "Monitoring: %s (refresh: %.1fs)" file_path state.refresh_interval)
    | Command command -> (Printf.sprintf "Terminal Plotter - Command", Printf.sprintf "Executing: %s (refresh: %.1fs)" command state.refresh_interval)
  in
  let title = I.string Style.title title_text in
  let subtitle = I.string Style.subtitle subtitle_text in

  let status =
    match state.last_error with
    | Some err -> I.string Style.error ("Error: " ^ err)
    | None -> I.string Style.text (Printf.sprintf "Charts: %d" (Array.length state.charts))
  in

  let header = title <-> subtitle <-> status <-> I.string Style.separator (String.make term_width '-') in

  (* Charts layout *)
  let chart_area_height = term_height - 6 in
  (* Reserve space for header (4 lines) and footer (2 lines) *)
  let num_charts = Array.length state.charts in

  let charts_content =
    if num_charts = 0 then
      (* Fill the chart area so the placeholder does not collapse to one row and
         make the layout jump once the real charts arrive. *)
      let placeholder =
        match state.last_error with
        | Some _ -> I.string Style.error "No charts initialized"
        | None -> I.string Style.text "Waiting for first reading..."
      in
      I.vsnap chart_area_height placeholder
    else
      (* Calculate optimal grid layout *)
      let layout = calculate_optimal_layout num_charts term_width chart_area_height in

      (* Create chart panels *)
      let chart_panels = Array.to_list (Array.map (fun chart -> create_chart_panel chart layout.chart_width layout.chart_height) state.charts) in

      (* Arrange charts in grid *)
      let rec arrange_in_grid charts cols acc current_row =
        match charts with
        | [] -> if current_row = [] then acc else I.hcat (List.rev current_row) :: acc
        | chart :: rest ->
            if List.length current_row = cols then arrange_in_grid charts cols (I.hcat (List.rev current_row) :: acc) []
            else arrange_in_grid rest cols acc (chart :: current_row)
      in
      let grid_rows = arrange_in_grid chart_panels layout.cols [] [] |> List.rev in
      I.vcat grid_rows
  in

  (* Footer *)
  let footer = I.string Style.separator (String.make term_width '-') <-> I.string Style.subtitle "[q] Quit | [r] Refresh now | [Ctrl+C] Force quit" in

  (* Combine all sections *)
  header <-> charts_content <-> footer

(* Event handling *)
type event_type =
  [ Unescape.event
  | `Resize of int * int
  | `End
  | `Timer
  ]

let get_event_with_timeout ~delay term =
  let open Notty_unix in
  if Term.pending term then (Term.event term :> event_type)
  else
    let open Unix in
    match select [ Term.fds term |> fst ] [] [] delay with
    | [], _, _ -> `Timer
    | _ :: _, _, _ -> (Term.event term :> event_type)
    | exception Unix_error (EINTR, _, _) -> (Term.event term :> event_type)

(* Heap sizing and optional memory diagnostics.

   A plotter is left running for weeks, so unbounded growth matters. Drawing one
   80x25 frame allocates about 390 kB, and at OCaml's default space_overhead of
   120 the major GC is lazy enough that it keeps claiming new pools rather than
   finishing a cycle and reusing the free ones. A swept pool goes back on the
   runtime's free list still mapped - only compaction unmaps it - so RSS is a
   high water mark that never falls. One instance here reached 10.1 GiB over
   29.7 days, around 450 MB a day, with the terminal never once resized and no
   input or read errors. It is not a leak: live_words does not move.

   Lowering space_overhead makes each promoted word pay for more marking and
   sweeping, so cycles are shorter and fewer pools are ever claimed at once.
   Measured with everything else held equal, 120 and 80 both climbed steadily
   while 40 settled within a minute and returned the same RSS for the following
   90 minutes, with no measurable difference in CPU. Compaction bounds it too,
   but only after the fact and with a pause, so the heap setting is preferred
   and the timer is off by default.

   TERMINAL_PLOTTER_SPACE_OVERHEAD  major heap slack, % (0 leaves the default)
   TERMINAL_PLOTTER_COMPACT_SECS    seconds between compactions (0 disables)
   TERMINAL_PLOTTER_LOG             path for the diagnostic log, or 1 for the
                                    default ~/.terminal-plotter-memory.log
   TERMINAL_PLOTTER_RSS_STEP        kB of growth that triggers a log line *)

let env_int name default =
  match Sys.getenv_opt name with
  | Some s -> ( try int_of_string s with _ -> default)
  | None -> default

let compact_secs = float_of_int (env_int "TERMINAL_PLOTTER_COMPACT_SECS" 0)
let space_overhead = env_int "TERMINAL_PLOTTER_SPACE_OVERHEAD" 40

let set_space_overhead () = if space_overhead > 0 then Gc.set { (Gc.get ()) with Gc.space_overhead }
let rss_step_kb = env_int "TERMINAL_PLOTTER_RSS_STEP" 256

let log_path =
  match Sys.getenv_opt "TERMINAL_PLOTTER_LOG" with
  | None | Some "" | Some "0" -> None
  | Some "1" -> ( try Some (Filename.concat (Sys.getenv "HOME") ".terminal-plotter-memory.log") with Not_found -> None)
  | Some path -> Some path

(* Reading /proc/self/status costs a file open, so only sample it every so many
   refreshes rather than on every one. *)
let rss_check_every = 64

let frames = ref 0
let resize_events = ref 0
let key_events = ref 0
let read_errors = ref 0

let rss_kb () =
  try
    In_channel.with_open_text "/proc/self/status" @@ fun ic ->
    let rec find () =
      match In_channel.input_line ic with
      | None -> -1
      | Some line when String.starts_with ~prefix:"VmRSS:" line -> ( try Scanf.sscanf line "VmRSS: %d" Fun.id with _ -> -1)
      | Some _ -> find ()
    in
    find ()
  with
  | _ -> -1

(* Gc.stat walks the heap, so it is only called for a line about to be written,
   and only when logging is switched on at all. *)
let log_line reason (w, h) rss =
  let t = Unix.localtime (Unix.gettimeofday ()) in
  let g = Gc.stat () in
  let q = Gc.quick_stat () in
  Printf.sprintf
    "%04d-%02d-%02d %02d:%02d:%02d  %-12s size=%dx%d  rss=%d kB  frames=%d heap_w=%d live_w=%d free_w=%d frag=%d minor_gc=%d major_gc=%d compact=%d  resizes=%d keys=%d read_errors=%d\n"
    (t.Unix.tm_year + 1900) (t.Unix.tm_mon + 1) t.Unix.tm_mday t.Unix.tm_hour t.Unix.tm_min t.Unix.tm_sec reason w h rss !frames g.Gc.heap_words
    g.Gc.live_words g.Gc.free_words g.Gc.fragments q.Gc.minor_collections q.Gc.major_collections q.Gc.compactions !resize_events !key_events !read_errors

let log_sample reason size rss =
  match log_path with
  | None -> ()
  | Some path -> (
      try Out_channel.with_open_gen [ Open_append; Open_creat ] 0o644 path @@ fun oc -> Out_channel.output_string oc (log_line reason size rss) with
      | _ -> ())

let last_size = ref (-1, -1)
let last_logged_rss = ref 0
let last_compact = ref 0.

let compact_now reason =
  Gc.compact ();
  let rss = rss_kb () in
  last_logged_rss := rss;
  last_compact := Unix.gettimeofday ();
  log_sample reason !last_size rss

(* SIGUSR1 compacts on demand, so a running plotter can be asked how much of its
   RSS is heap slack without waiting for the timer: kill -USR1 <pid> *)
let install_compact_signal () =
  try Sys.set_signal Sys.sigusr1 (Sys.Signal_handle (fun _ -> compact_now "compact-usr1")) with
  | _ -> ()

(* Read the terminal size, compacting on schedule and recording growth. *)
let current_size term =
  let size = Notty_unix.Term.size term in
  incr frames;
  let now = Unix.gettimeofday () in
  if size <> !last_size then (
    let reason = if !last_size = (-1, -1) then "start" else "resize" in
    last_size := size;
    let rss = rss_kb () in
    last_logged_rss := rss;
    log_sample reason size rss)
  else if compact_secs > 0. && now -. !last_compact >= compact_secs then (
    last_size := size;
    compact_now "compact-timer")
  else if !frames mod rss_check_every = 0 then (
    let rss = rss_kb () in
    if rss - !last_logged_rss >= rss_step_kb then (
      last_logged_rss := rss;
      log_sample "rss-step" size rss));
  size

(* Main event loop *)
let run_plotter data_source refresh_interval chart_specs =
  let open Notty_unix in
  (* Initialize state with terminal dimensions *)
  let term = Term.create () in
  set_space_overhead ();
  install_compact_signal ();
  last_compact := Unix.gettimeofday ();

  (* Draw the frame before taking the first reading: reading can block for as
     long as an --exec command takes, and a blank terminal until it returns is
     indistinguishable from a hang. *)
  let starting_state = { data_source; refresh_interval; charts = [||]; last_error = None } in
  Term.image term (render_ui starting_state (current_size term));

  (* [pending] is the reading taken during initialisation, used for the first
     frame so that a slow data source is not read twice before anything shows. *)
  let initial_state, pending =
    match initialize_charts data_source chart_specs with
    | Ok (charts, values) -> ({ starting_state with charts }, Some values)
    | Error msg -> ({ starting_state with last_error = Some msg }, None)
  in

  let rec event_loop state deadline pending =
    let now = Unix.gettimeofday () in
    let size = current_size term in
    let due = deadline <= now in

    (* Check if it's time to update data *)
    let updated_state, new_deadline =
      if due then
        let current_width, current_height = size in
        let reading =
          match pending with
          | Some values -> Ok values
          | None -> read_data state.data_source
        in
        let updated_state =
          match reading with
          | Ok new_values ->
              let num_charts = Array.length state.charts in
              let chart_area_height = current_height - 6 in
              let layout = calculate_optimal_layout num_charts current_width chart_area_height in
              let updated_charts = update_charts state.charts new_values layout.chart_width in
              { state with charts = updated_charts; last_error = None }
          | Error msg ->
              incr read_errors;
              { state with last_error = Some msg }
        in
        (updated_state, now +. refresh_interval)
      else (state, deadline)
    in
    let pending = if due then None else pending in

    (* Render current state *)
    Term.image term (render_ui updated_state size);

    (* Handle events with timeout *)
    let timeout = new_deadline -. now in
    match get_event_with_timeout ~delay:timeout term with
    | `End
    | `Key (`Escape, [])
    | `Key (`ASCII 'q', [])
    | `Key (`ASCII 'C', [ `Ctrl ]) ->
        ()
    | `Key (`ASCII 'r', []) ->
        (* Force refresh - set deadline to now *)
        incr key_events;
        event_loop updated_state now pending
    | `Resize _ ->
        (* Handle terminal resize - layout will be recalculated on next render.
           Counted even when Term.size is unchanged, so a SIGWINCH storm that
           never alters the geometry is still visible in the log. *)
        incr resize_events;
        event_loop updated_state new_deadline pending
    | `Timer -> event_loop updated_state new_deadline pending
    | _ ->
        incr key_events;
        event_loop updated_state new_deadline pending
  in

  let start_time = Unix.gettimeofday () in
  event_loop initial_state start_time pending;
  Term.release term

open Cmdliner

(* Command line interface *)
let file_arg =
  let doc = "Path to the file to monitor and plot" in
  Arg.(value & opt (some string) None & info [ "file" ] ~docv:"FILE" ~doc)

let exec_arg =
  let doc = "Execute command and plot its output" in
  Arg.(value & opt (some string) None & info [ "exec" ] ~docv:"COMMAND" ~doc)

let refresh_interval_arg =
  let doc = "Refresh interval in seconds" in
  Arg.(value & opt float 2.0 & info [ "i"; "interval" ] ~docv:"SECONDS" ~doc)

let value_arg =
  let doc =
    "Value chart definition: 'Label:expression' or just 'expression'. Expression can use c0, c1, etc. for columns or r1c2 for row,column indexing and math \
     operators +, -, *, /, %, ()"
  in
  Arg.(value & opt_all string [] & info [ "value" ] ~docv:"SPEC" ~doc)

let counter_arg =
  let doc =
    "Counter chart definition (shows deltas): 'Label:expression' or just 'expression'. Expression can use c0, c1, etc. for columns or r1c2 for row,column \
     indexing and math operators +, -, *, /, %, ()"
  in
  Arg.(value & opt_all string [] & info [ "counter" ] ~docv:"SPEC" ~doc)

let profile_arg =
  let doc = "Profile name from ~/.terminal-plotter config file" in
  Arg.(value & pos 0 (some string) None & info [] ~docv:"PROFILE" ~doc)

(* Config file handling *)
let get_config_file_path () =
  let home =
    try Sys.getenv "HOME" with
    | Not_found -> "."
  in
  Filename.concat home ".terminal-plotter"

let split_shell_args str =
  let len = String.length str in
  let rec parse i current_arg in_quotes args =
    if i >= len then
      let final_args = if String.length current_arg > 0 then current_arg :: args else args in
      List.rev final_args
    else
      match str.[i] with
      | '"' when not in_quotes -> parse (i + 1) current_arg true args
      | '"' when in_quotes -> parse (i + 1) current_arg false args
      | ' ' when not in_quotes -> if String.length current_arg > 0 then parse (i + 1) "" false (current_arg :: args) else parse (i + 1) "" false args
      | c -> parse (i + 1) (current_arg ^ String.make 1 c) in_quotes args
  in
  parse 0 "" false []

let parse_config_line line =
  let trimmed = String.trim line in
  if String.length trimmed = 0 || String.get trimmed 0 = '#' then None
  else
    match split_shell_args trimmed with
    | profile_name :: args -> Some (profile_name, args)
    | [] -> None

let load_config_file () =
  let config_path = get_config_file_path () in
  try
    let lines = In_channel.with_open_text config_path @@ fun ic -> In_channel.input_lines ic in
    let lines = List.filter (fun s -> String.trim s <> "") lines in
    List.filter_map parse_config_line lines
  with
  | Sys_error _ -> [] (* Config file doesn't exist *)

let find_profile profile_name configs = List.find_opt (fun (name, _) -> name = profile_name) configs

let run profile_opt file_path exec_command value_specs counter_specs refresh_interval =
  Printexc.record_backtrace true;
  try
    (* Check if we should load a profile *)
    let final_file_path, final_exec_command, final_value_specs, final_counter_specs =
      match profile_opt with
      | Some profile_name -> (
          let configs = load_config_file () in
          match find_profile profile_name configs with
          | Some (_, config_args) -> (
              (* Use Cmdliner to parse config arguments *)
              let config_argv = Array.of_list ("terminal-plotter" :: config_args) in
              let config_term = Term.(const (fun f e v c _ -> (f, e, v, c)) $ file_arg $ exec_arg $ value_arg $ counter_arg $ refresh_interval_arg) in
              let _, parse_result = Cmd.eval_peek_opts ~argv:config_argv config_term in
              match parse_result with
              | Ok (`Ok (config_file, config_exec, config_values, config_counters)) ->
                  (* Merge config with command line args (command line takes precedence) *)
                  let merged_file =
                    match file_path with
                    | Some f -> Some f
                    | None -> config_file
                  in
                  let merged_exec =
                    match exec_command with
                    | Some e -> Some e
                    | None -> config_exec
                  in
                  let merged_values = value_specs @ config_values in
                  let merged_counters = counter_specs @ config_counters in
                  (merged_file, merged_exec, merged_values, merged_counters)
              | Ok (`Version | `Help) ->
                  Printf.eprintf "Unexpected version/help in profile '%s'\n" profile_name;
                  exit 1
              | Error _ ->
                  Printf.eprintf "Error parsing profile '%s' arguments\n" profile_name;
                  exit 1)
          | None ->
              Printf.eprintf "Profile '%s' not found in ~/.terminal-plotter\n" profile_name;
              exit 1)
      | None -> (file_path, exec_command, value_specs, counter_specs)
    in

    let data_source =
      match (final_exec_command, final_file_path) with
      | Some command, _ -> Command command
      | None, Some file -> File file
      | None, None ->
          Printf.eprintf "Error: Either --file FILE, or --exec COMMAND, or a profile must be provided\n";
          exit 1
    in
    let chart_specs = List.map (fun spec -> (spec, Chart.Value)) final_value_specs @ List.map (fun spec -> (spec, Chart.Counter)) final_counter_specs in
    run_plotter data_source refresh_interval chart_specs
  with
  | exn ->
      Printf.eprintf "Error: %s\n" (Printexc.to_string exn);
      exit 1

let cmd =
  let doc = "Real-time terminal plotting of data files and command output" in
  let info = Cmd.info "terminal-plotter" ~doc in
  Cmd.v info Term.(const run $ profile_arg $ file_arg $ exec_arg $ value_arg $ counter_arg $ refresh_interval_arg)

let () = exit (Cmd.eval cmd)
