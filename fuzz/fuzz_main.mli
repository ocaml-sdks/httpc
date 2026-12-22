(** What the harnesses share: where their inputs come from. *)

val current : string ref
(** The file being replayed, if any: [""] when the input comes from AFL. *)

val run : (string -> unit) -> unit
(** [run check] checks the files, and those of the directories, that the command
    line names, each in turn: this replays a corpus. Without arguments, it
    checks stdin, as AFL runs it. When [afl-persistent] is installed, one
    process then checks many inputs, which is hundreds of times faster: [check]
    must leave nothing behind that changes what the next input does. *)
