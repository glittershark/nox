let () =
  Memtrace.trace_if_requested ~context:"nox" ();
  Command_unix.run Nox.command
;;
