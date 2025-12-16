(* MDX/Markdown frontmatter parser *)
let parse_frontmatter content =
  let lines = String.split_on_char '\n' content in
  match lines with
  | "---" :: rest ->
    let rec extract_frontmatter acc = function
      | "---" :: remaining -> (List.rev acc, String.concat "\n" remaining)
      | line :: remaining -> extract_frontmatter (line :: acc) remaining
      | [] -> (List.rev acc, "")
    in
    let (fm_lines, markdown) = extract_frontmatter [] rest in
    let frontmatter =
      List.fold_left (fun acc line ->
        match String.split_on_char ':' line with
        | key :: value_parts ->
          let key = String.trim key in
          let value = String.concat ":" value_parts |> String.trim in
          (key, value) :: acc
        | _ -> acc
      ) [] fm_lines
    in
    (Some frontmatter, String.trim markdown)
  | _ -> (None, content)

(* Replace image paths in markdown *)
let rewrite_image_paths markdown post_name =
  (* First, rewrite markdown image syntax *)
  let pattern = Re.Pcre.re "!\\[([^\\]]*)\\]\\(/static/images/([^)]+)\\)" in
  let compiled = Re.compile pattern in
  let result = Re.replace compiled ~f:(fun group ->
    let alt = Re.Group.get group 1 in
    let img_name = Re.Group.get group 2 in
    Printf.sprintf "![%s](/api/blog/%s/photo/%s)" alt post_name img_name
  ) markdown in

  (* Also rewrite HTML img tags *)
  let html_pattern = Re.Pcre.re "src=\"/static/images/([^\"]+)\"" in
  let html_compiled = Re.compile html_pattern in
  Re.replace html_compiled ~f:(fun group ->
    let img_name = Re.Group.get group 1 in
    Printf.sprintf "src=\"/api/blog/%s/photo/%s\"" post_name img_name
  ) result

(* Convert markdown to HTML *)
let markdown_to_html markdown =
  let doc = Omd.of_string markdown in
  Omd.to_html doc

module Env = struct
  let server_interface =
    match Sys.getenv "SERVER_INTERFACE" with
    | interface -> interface
    | exception Not_found ->
      let interface = "0.0.0.0" in
      Dream.log "SERVER_INTERFACE unset. Using %s@." interface;
      interface

  let server_port =
    match Sys.getenv "SERVER_PORT" with
    | port -> port
    | exception Not_found ->
      let port = "8080" in
      Dream.log "SERVER_PORT unset. Using %s@." port;
      port

  let server_url =
    match Sys.getenv "SERVER_URL" with
    | url -> url
    | exception Not_found ->
      let url = Format.sprintf "http://localhost:%s" server_port in
      Dream.log "SERVER_URL unset. Client will talk to %s@." url;
      url

  let cwd = Sys.getcwd ()

  let data_dir =
    match Sys.getenv "DATA_DIR" with
    | dir -> dir
    | exception Not_found ->
      (* Use parent directory to ensure data/ is at project root, not in server/ subdirectory *)
      let parent = Filename.dirname cwd in
      parent ^ "/data"

  let server_log_level =
    let level_of_string = function
      | "error" -> `Error
      | "warning" -> `Warning
      | "info" -> `Info
      | "debug" | "DEBUG" | _ -> `Debug
    in
    match Sys.getenv "SERVER_LOG_LEVEL" with
    | log_level -> level_of_string log_level
    | exception Not_found ->
      let log_level = "debug" in
      Dream.log "SERVER_LOG_LEVEL unset. Using %s@." log_level;
      level_of_string log_level

  let get_public =
    match Sys.getenv "PUBLIC_STORE" with
    | "fs" | "filesystem" | "disk" -> `Disk_read
    | "bin" | "binary" | _ | (exception Not_found) -> `Memory_read
end

let public_route request =
  match Env.get_public with
  | `Disk_read ->
    Dream.info (fun log -> log ~request "[Disk read] request for data: %s" (Dream.target request));
    Dream.static "public" request
  | `Memory_read ->
    let loader _root path _request =
      Dream.log "[Memory read] request for %s" path;
      match Public.read path with
      | None ->
        Dream.warning (fun log -> log ~request "[Memory read] Not found!");
        Dream.empty `Not_Found
      | Some script ->
        Dream.log "[Memory read] success";
        Dream.respond script
    in
    Dream.static ~loader "" request

let index_page_template url =
  let%lwt index = public_route (Dream.request ~target:"index.html" "") in
  let%lwt content = Dream.body index in
  (* Simple string replacement for server URL - avoid Scanf for large HTML *)
  let content =
    let re = Re.str "%s" in
    let compiled = Re.compile re in
    Re.replace_string compiled ~by:url content
  in
  Lwt.return content

let index_page = ref ""

let index_route _ =
  if !index_page == "" then (
    let%lwt ready_index_page = index_page_template Env.server_url in
    index_page := ready_index_page;
    Dream.html !index_page)
  else
    Dream.html !index_page

let get_timestamp () =
  let now = Int64.of_float (Unix.time ()) in
  now

type file_data =
  { filename : string
  ; content : string
  }

let rec mkdir_p path =
  try Unix.mkdir path 0o755 with
  | Unix.Unix_error (Unix.EEXIST, _, _) -> ()
  | Unix.Unix_error (Unix.ENOENT, _, _) as e ->
    let parent = Filename.dirname path in
    if parent <> path then (
      mkdir_p parent;
      Unix.mkdir path 0o755)
    else
      raise e

let upload_route request =
  let%lwt parts = Dream.multipart request in
  match parts with
  | `Wrong_content_type -> Dream.respond ~code:400 "Wrong content type"
  | `Ok parts
  | `Expired (parts, _)
  | `Wrong_session parts
  | `Invalid_token parts
  | `Missing_token parts
  | `Many_tokens parts ->
    let files =
      List.fold_left
        (fun acc -> function
          | "photos", values ->
            List.fold_left
              (fun acc -> function
                | Some filename, content when
                    String.ends_with ~suffix:".jpg" filename ||
                    String.ends_with ~suffix:".jpeg" filename ||
                    String.ends_with ~suffix:".JPG" filename ||
                    String.ends_with ~suffix:".JPEG" filename ->
                  { filename; content } :: acc
                | _ -> acc)
              acc
              values
          | _ -> acc)
        []
        parts
    in
    (match files with
     | [] -> Dream.respond ~code:400 "No photo files uploaded"
     | files ->
       let ulid = Ulid.ulid () in
       let post_name = "post_" ^ ulid in
       let post_dir = Env.data_dir ^ "/posts/" ^ post_name in
       let photos_dir = post_dir ^ "/photos" in
       let outputs_dir = post_dir ^ "/outputs" in

       mkdir_p photos_dir;
       mkdir_p outputs_dir;

       (* Save all uploaded photos *)
       let%lwt () =
         Lwt_list.iter_s
           (fun { filename; content } ->
             let sanitized_filename =
               filename
               |> String.map (function
                 | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '_' | '-') as c -> c
                 | _ -> '_')
             in
             let file_path = photos_dir ^ "/" ^ sanitized_filename in
             Lwt_io.with_file ~mode:Lwt_io.Output file_path (fun oc -> Lwt_io.write oc content))
           files
       in

       Dream.log "Uploaded %d photos to post: %s" (List.length files) post_name;

       let result = `Assoc [
         ("post_name", `String post_name);
         ("photo_count", `Int (List.length files));
         ("status", `String "uploaded")
       ] in
       Dream.respond ~headers:[("Content-Type", "application/json")] (Yojson.Safe.to_string result))

let blog_progress_sse_route request =
  let post_name = Dream.param request "post_name" in
  Dream.log "Starting blog generation SSE connection for post: %s" post_name;
  Dream.stream
    ~headers:
      [ "Content-Type", "text/event-stream"
      ; "Cache-Control", "no-cache"
      ; "Connection", "keep-alive"
      ]
    (fun stream ->
      let%lwt () = Dream.write stream "data: {\"status\":\"connected\"}\n\n" in
      let%lwt () = Dream.flush stream in

      let run_blog_generation () =
        let post_dir = Env.data_dir ^ "/posts/" ^ post_name in

        if not (Sys.file_exists post_dir) then (
          let () = Dream.log "Post directory not found: %s" post_dir in
          let%lwt () = Dream.write stream "data: {\"status\":\"error\",\"message\":\"Post not found\"}\n\n" in
          let%lwt () = Dream.flush stream in
          Lwt.return_unit
        ) else (
          let parent_dir = Filename.dirname Env.cwd in
          let () = Dream.log "Running command: cd %s && uv run python -u run_all.py --post %s" parent_dir post_name in

          let%lwt result =
            Lwt_process.with_process_full
              ~cwd:parent_dir
              ("uv", [|"uv"; "run"; "python"; "-u"; "run_all.py"; "--post"; post_name|])
              (fun proc ->
                let%lwt () = Lwt_io.close proc#stdin in

                let last_lines = ref [] in
                let max_last_lines = 5 in

                let rec read_output () =
                  try%lwt
                    let%lwt line = Lwt_io.read_line proc#stdout in
                    let () = Dream.log "Script output: %s" line in

                    (* Keep track of last few lines for error reporting *)
                    last_lines := line :: !last_lines;
                    if List.length !last_lines > max_last_lines then
                      last_lines := List.rev !last_lines |> (fun l -> List.tl l) |> List.rev;

                    (* Check if this line contains photo information *)
                    (* Look for pattern: "  filename.jpg -> new-filename.jpg" *)
                    let photo_name_opt =
                      try
                        let arrow_idx = String.index line '>' in
                        if arrow_idx > 0 && String.get line (arrow_idx - 1) = '-' then
                          (* Found "->", extract filename after it *)
                          let after_arrow = String.sub line (arrow_idx + 1) (String.length line - arrow_idx - 1) in
                          let trimmed = String.trim after_arrow in
                          if String.ends_with ~suffix:".jpg" trimmed ||
                             String.ends_with ~suffix:".jpeg" trimmed ||
                             String.ends_with ~suffix:".JPG" trimmed ||
                             String.ends_with ~suffix:".JPEG" trimmed then
                            Some trimmed
                          else
                            None
                        else
                          None
                      with Not_found -> None
                    in

                    (* Send progress message with optional photo name *)
                    let json_msg = match photo_name_opt with
                      | Some photo_name ->
                        `Assoc [
                          ("status", `String "progress");
                          ("message", `String line);
                          ("photo_name", `String photo_name)
                        ]
                      | None ->
                        `Assoc [
                          ("status", `String "progress");
                          ("message", `String line)
                        ]
                    in
                    let%lwt () = Dream.write stream ("data: " ^ Yojson.Safe.to_string json_msg ^ "\n\n") in
                    let%lwt () = Dream.flush stream in
                    read_output ()
                  with
                  | End_of_file ->
                    let () = Dream.log "Python script finished" in
                    Lwt.return_unit
                  | exn ->
                    let () = Dream.log "Error reading output: %s" (Printexc.to_string exn) in
                    Lwt.return_unit
                in

                let%lwt () = read_output () in
                let%lwt stderr = Lwt_io.read proc#stderr in
                if stderr <> "" then
                  Dream.log "Script stderr: %s" stderr;
                let%lwt status = proc#status in
                Lwt.return (status, List.rev !last_lines, stderr))
          in

          let (exit_status, last_lines, stderr) = result in
          let%lwt () = match exit_status with
            | Unix.WEXITED 0 ->
              let () = Dream.log "Blog generation completed successfully for post: %s" post_name in
              let output_dir = post_dir ^ "/outputs" in
              let blog_file = output_dir ^ "/blog-post.mdx" in

              if Sys.file_exists blog_file then (
                let () = Dream.log "Blog file exists: %s" blog_file in
                Dream.write stream "data: {\"status\":\"completed\",\"has_blog\":true}\n\n"
              ) else (
                let () = Dream.log "No blog file found at: %s" blog_file in
                Dream.write stream "data: {\"status\":\"completed\",\"has_blog\":false}\n\n"
              )
            | _ ->
              let () = Dream.log "Blog generation failed. stderr: %s" stderr in
              let error_msg =
                if stderr <> "" then stderr
                else if last_lines <> [] then
                  (* Use last stdout lines as error message *)
                  String.concat "\n" last_lines
                else "Processing failed"
              in
              let json_msg = `Assoc [
                ("status", `String "error");
                ("message", `String error_msg)
              ] in
              Dream.write stream ("data: " ^ Yojson.Safe.to_string json_msg ^ "\n\n")
          in
          let%lwt () = Dream.flush stream in
          Lwt.return_unit
        )
      in

      run_blog_generation ()
    )

let blog_result_route request =
  let post_name = Dream.param request "post_name" in
  let post_dir = Env.data_dir ^ "/posts/" ^ post_name in
  let output_dir = post_dir ^ "/outputs" in
  let blog_file = output_dir ^ "/blog-post.mdx" in
  let photos_dir = output_dir ^ "/photos" in

  if not (Sys.file_exists blog_file) then
    Dream.respond ~code:404 "Blog post not found"
  else
    let%lwt mdx_content = Lwt_io.with_file ~mode:Lwt_io.Input blog_file Lwt_io.read in

    (* Parse frontmatter and content *)
    let (frontmatter_opt, markdown) = parse_frontmatter mdx_content in

    Dream.log "Raw markdown length: %d chars" (String.length markdown);
    Dream.log "First 500 chars: %s" (String.sub markdown 0 (min 500 (String.length markdown)));

    (* Rewrite image paths *)
    let markdown_with_paths = rewrite_image_paths markdown post_name in

    (* Convert to HTML *)
    let html_content = markdown_to_html markdown_with_paths in

    Dream.log "HTML content length: %d chars" (String.length html_content);
    Dream.log "First 500 chars of HTML: %s" (String.sub html_content 0 (min 500 (String.length html_content)));

    (* Extract frontmatter fields *)
    let get_fm_field fm key default =
      match fm with
      | Some fields ->
        (match List.assoc_opt key fields with
         | Some v -> v
         | None -> default)
      | None -> default
    in

    let title = get_fm_field frontmatter_opt "title" "Untitled" in
    let date = get_fm_field frontmatter_opt "date" "" in
    let authors = get_fm_field frontmatter_opt "authors" "" in

    (* Get list of photo files *)
    let photo_files =
      if Sys.file_exists photos_dir && Sys.is_directory photos_dir then
        Array.to_list (Sys.readdir photos_dir)
        |> List.filter (fun f ->
          String.ends_with ~suffix:".jpg" f ||
          String.ends_with ~suffix:".jpeg" f ||
          String.ends_with ~suffix:".JPG" f ||
          String.ends_with ~suffix:".JPEG" f)
      else
        []
    in

    let result = `Assoc [
      ("html_content", `String html_content);
      ("raw_markdown", `String markdown_with_paths);
      ("title", `String title);
      ("date", `String date);
      ("authors", `String authors);
      ("photos", `List (List.map (fun f -> `String f) photo_files));
      ("post_name", `String post_name)
    ] in
    Dream.respond ~headers:[("Content-Type", "application/json")] (Yojson.Safe.to_string result)

let photo_route request =
  let post_name = Dream.param request "post_name" in
  let photo_name = Dream.param request "photo_name" in
  let post_dir = Env.data_dir ^ "/posts/" ^ post_name in
  let photo_path = post_dir ^ "/outputs/photos/" ^ photo_name in

  if not (Sys.file_exists photo_path) then
    Dream.respond ~code:404 "Photo not found"
  else
    let%lwt content = Lwt_io.with_file ~mode:Lwt_io.Input photo_path Lwt_io.read in
    Dream.respond ~headers:[
      ("Content-Type", "image/jpeg");
      ("Content-Disposition", Printf.sprintf "inline; filename=\"%s\"" photo_name)
    ] content

let () =
  let dir = Env.data_dir in
  if not (Sys.file_exists dir) then mkdir_p dir;
  let posts_dir = dir ^ "/posts" in
  if not (Sys.file_exists posts_dir) then mkdir_p posts_dir;

  Dream.initialize_log ~level:Env.server_log_level ();
  Dream.run ~port:(int_of_string Env.server_port) ~interface:Env.server_interface
  @@ Dream.logger
  @@ Dream.router
       [ Dream.post "/api/upload" upload_route
       ; Dream.get "/api/blog/:post_name/progress" blog_progress_sse_route
       ; Dream.get "/api/blog/:post_name/result" blog_result_route
       ; Dream.get "/api/blog/:post_name/photo/:photo_name" photo_route
       ; Dream.get "/public/**" public_route
       ; Dream.get "/**" index_route
       ]
