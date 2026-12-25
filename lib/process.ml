open! Core
open! Import

let run ~prog ~args ?(env = []) () =
  (* stderr goes to a file, not a pipe, so that the process can't block writing to it
     while we're reading stdout *)
  let stderr_path = Filename_unix.temp_file "nox" ".stderr" in
  let stderr = Core_unix.openfile stderr_path ~mode:[ O_RDWR ] in
  Core_unix.unlink stderr_path;
  Exn.protect
    ~finally:(fun () -> Core_unix.close stderr)
    ~f:(fun () ->
      match
        Core_unix.create_process_with_fds
          ~prog
          ~args
          ~env:(`Extend env)
          ~stdin:Generate
          ~stdout:Generate
          ~stderr:(Use_this stderr)
          ()
      with
      | exception Core_unix.Unix_error (error, _, _) ->
        Error [%string "cannot run %{prog}: %{Core_unix.Error.message error}"]
      | { pid; stdin; stdout; stderr = `Did_not_create_fd } ->
        Core_unix.close stdin;
        let output =
          let channel = Core_unix.in_channel_of_descr stdout in
          Exn.protect
            ~finally:(fun () -> In_channel.close channel)
            ~f:(fun () -> In_channel.input_all channel)
        in
        (match Core_unix.waitpid pid with
         | Ok () -> Ok output
         | Error _ ->
           let (_ : int64) = Core_unix.lseek stderr 0L ~mode:SEEK_SET in
           let errors = In_channel.input_all (Core_unix.in_channel_of_descr stderr) in
           (match
              String.split_lines errors
              |> List.filter ~f:(fun line -> not (String.is_empty (String.strip line)))
              |> List.last
            with
            | Some line ->
              Error (String.chop_prefix_if_exists (String.strip line) ~prefix:"error: ")
            | None -> Error [%string "%{prog} failed"])))
;;
