(** Text questions' regexes, matched per code point.

    [Re] matches bytes, so on UTF-8 text [.] would match half a character and
    [{2,30}] would count bytes. ask therefore maps the pattern and the answer
    to one byte per code point before matching: ASCII stays as it is, each
    non-ASCII character the pattern names gets a byte of its own, and every
    other non-ASCII character shares one byte. [.], counted repetitions,
    [[äöü]], [ä+] and negated classes such as [[^,]] then work per character.

    Limits of the mapping:
    - a class range needs ASCII endpoints ([[a-z]], not [[à-ÿ]]): ranges over
      non-ASCII characters are rejected;
    - a pattern names at most {!max_named} distinct non-ASCII characters;
    - [\w], [\b] and [[:alpha:]] count every non-ASCII character as a letter,
      and [\s], [\d] and [[:punct:]] match no non-ASCII character. *)

type t

(** 61: the bytes that stand for named characters. *)
val max_named : int

(** [compile pattern] parses [pattern] (Perl syntax, [.] matches newlines too)
    anchored at both ends, or says in a few words why it can't:
    - ["syntax"], ["unsupported feature"];
    - ["not valid UTF-8"];
    - ["range with a non-ASCII endpoint"];
    - ["too many distinct non-ASCII characters"]. *)
val compile : string -> (t, string) result

(** [matches t value] is [true] when the whole of [value] matches. *)
val matches : t -> string -> bool
