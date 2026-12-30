# Every size limit of agy 1.6.5, Google Antigravity's CLI, and the splitter for
# a text over one. agy cuts what is over a limit and says so in one line at
# most, so nothing here may be left to it.
{ lib }:

let
  limits = rec {
    # A SKILL.md's body, without its frontmatter.
    skillBodyBytes = 24000;
    # One `read_file` call. Its bytes count `N: ` before each line: see lineSize.
    read = {
      lines = 800;
      bytes = 46080;
    };
    # A file a role's `rules:` names, without its frontmatter.
    ruleFileBytes = 24000;
    # What one hook adds to a session. agy cuts near 48,900.
    injectedStepBytes = 48000;
    # What one hook prints. agy drops a longer answer whole, with no sign.
    hookOutputBytes = 1048576;
    # What we put in one such answer: 5% stay free.
    answerBytes = hookOutputBytes * 95 / 100;
    # What a text may grow after it was measured here: tools/relocate writes
    # store paths for its ~/.claude ones, about 1,200 bytes in our longest.
    growthBytes = 2000;
  };

  # text -> its parts, in order: joined they are the text, and each fits
  # `{ lines; bytes; }` as one read. It cuts between lines only, so never inside
  # a character. Each part takes all the lines that fit.
  split =
    max: text:
    let
      step =
        state: line:
        let
          number = lib.length state.part + 1;
          size = state.size + lineSize number line;
          alone = lineSize 1 line;
        in
        if alone > max.bytes then
          throw "split: line ${toString (state.line + 1)} takes ${toString alone} bytes, over the ${toString max.bytes} of one part"
        else if number <= max.lines && size <= max.bytes then
          state
          // {
            inherit size;
            line = state.line + 1;
            part = state.part ++ [ line ];
          }
        else
          {
            line = state.line + 1;
            done = state.done ++ [ state.part ];
            part = [ line ];
            size = alone;
          };
      end = lib.foldl' step {
        line = 0;
        done = [ ];
        part = [ ];
        size = 0;
      } (linesOf text);
    in
    map lib.concatStrings (end.done ++ lib.optional (end.part != [ ]) end.part);

  # What `read_file` counts for a line: `N: <line>`, and a newline between two.
  lineSize =
    number: line:
    lib.stringLength "${toString number}: ${lib.removeSuffix "\n" line}"
    + (if number == 1 then 0 else 1);

  # Each line with its own newline, which the last one may lack.
  linesOf =
    text:
    let
      pieces = lib.splitString "\n" text;
      rest = lib.last pieces;
    in
    map (line: line + "\n") (lib.init pieces) ++ lib.optional (rest != "") rest;

  # Laws, over every text of 0 to 6 of these pieces and one with two-digit line
  # numbers. Both of `tiny`'s limits bind, and its longest line just fits.
  check =
    let
      pieces = [
        "a"
        "é"
        "\n"
      ];
      longer = texts: lib.concatMap (text: map (piece: text + piece) pieces) texts;
      texts =
        lib.concatLists (lib.genList (n: lib.foldl' (acc: _: longer acc) [ "" ] (lib.range 1 n)) 7)
        ++ [ (lib.concatStrings (lib.replicate 25 "é\n")) ];
      tiny = {
        lines = 2;
        bytes = 15;
      };
      # Its limits first bind on a line with a two-digit number.
      wide = {
        lines = 12;
        bytes = 65;
      };
      # The text as read_file prints it, the plain way.
      rendered =
        text:
        lib.concatStringsSep "\n" (
          lib.imap1 (n: line: "${toString n}: ${line}") (lib.splitString "\n" (lib.removeSuffix "\n" text))
        );
      fits =
        max: part:
        lib.length (lib.splitString "\n" (rendered part)) <= max.lines
        && lib.stringLength (rendered part) <= max.bytes;
      holdsFor =
        max: text:
        let
          parts = split max text;
          firstLine = part: lib.head (lib.splitString "\n" part) + "\n";
        in
        assert lib.assertMsg (
          lib.concatStrings parts == text
        ) "split: the parts of ${builtins.toJSON text} do not join to it";
        assert lib.assertMsg (lib.all (
          part: part != ""
        ) parts) "split: ${builtins.toJSON text} has an empty part";
        assert lib.assertMsg (lib.all (fits max) parts)
          "split: a part of ${builtins.toJSON text} is over a limit";
        assert lib.assertMsg (lib.all (lib.hasSuffix "\n") (
          lib.dropEnd 1 parts
        )) "split: ${builtins.toJSON text} is cut inside a line";
        assert lib.assertMsg (lib.all lib.id (
          lib.zipListsWith (part: next: !fits max (part + firstLine next)) parts (lib.drop 1 parts)
        )) "split: ${builtins.toJSON text} has a part with room for the next line";
        true;
    in
    assert lib.all (holdsFor tiny) texts;
    assert lib.all (holdsFor wide) texts;
    assert lib.assertMsg (
      !(builtins.tryEval (
        split {
          lines = 2;
          bytes = 4;
        } "ab\n"
      )).success
    ) "split: a line over the limit did not throw";
    true;
in
{
  inherit
    limits
    split
    check
    ;
}
