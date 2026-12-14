(** Cleaning of names that come from clients. *)

(** [filename ~fallback ~mime name] is a filename that is safe to store and to
    put in a [Content-Disposition] header:

    - only the part after the last [/] or [\ ] is kept;
    - control characters (including CR and LF), bidirectional formatting
      characters, quotes, [<>:|*?;] and bytes that are not valid UTF-8 are
      dropped;
    - blanks and dots are trimmed from both ends;
    - [Mime.extension mime] is appended when the name's extension doesn't match
      it ([invoice.pdf.exe] holding a PDF becomes [invoice.pdf.exe.pdf]);
    - the result has at most {!Limits.filename} code points, and truncation
      keeps the extension;
    - when nothing is left, it is [fallback] followed by that extension. *)
val filename : fallback:string -> mime:string -> string -> string

(** [label s] is [String.trim s]. Template and integrator labels go through it
    before they are compared or stored. *)
val label : string -> string
