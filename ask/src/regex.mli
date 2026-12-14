(** Text questions' regexes, matched per code point.

    [Re] matches bytes, so on UTF-8 [.] would match half a character and
    [{2,30}] would count bytes. Pattern and answer are therefore mapped to one
    byte per code point: ASCII as is, each non-ASCII character the pattern
    names to a byte of its own, all other non-ASCII characters to one shared
    byte. [.], counted repetitions, [[äöü]], [ä+] and negated classes such as
    [[^,]] then work per character.

    Limits:
    - class ranges need ASCII endpoints ([[a-z]], not [[à-ÿ]]);
    - a pattern names at most {!max_named} distinct non-ASCII characters;
    - [\w], [\b] and [[:alpha:]] count every non-ASCII character as a letter;
      [\s], [\d] and [[:punct:]] match none. *)

type t

(** 61: the bytes available for named characters. *)
val max_named : int

(** [compile pattern] compiles [pattern] (Perl syntax, [.] matches newlines)
    anchored at both ends, or says why it can't:
    - ["syntax"], ["unsupported feature"];
    - ["not valid UTF-8"];
    - ["range with a non-ASCII endpoint"];
    - ["too many distinct non-ASCII characters"]. *)
val compile : string -> (t, string) result

(** [matches t value]: the whole of [value] matches. *)
val matches : t -> string -> bool
