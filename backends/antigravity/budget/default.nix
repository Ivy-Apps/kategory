# Every size limit of agy 1.6.5, Google Antigravity's CLI, and the splitter for
# a text over one. agy cuts what is over a limit and says so in one line at
# most, so nothing here may be left to it.
{ lib }:

let
  limits = {
    # A SKILL.md's body, without its frontmatter.
    skillBodyBytes = 24000;
    # One `read_file` call. Its bytes are those of the rendered text, `N: `
    # before each line included: see renderedSize.
    read = {
      lines = 800;
      bytes = 46080;
    };
    # A file a role's `rules:` names, without its frontmatter.
    ruleFileBytes = 24000;
    # What one hook adds to a session. agy cuts near 48,900.
    injectedStepBytes = 48000;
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

  # The bytes `read_file` counts for a text: each line as `N: <line>`, with a
  # newline between two lines and none after the last.
  renderedSize = text: lib.foldl' builtins.add 0 (lib.imap1 lineSize (linesOf text));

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
      throws = value: !(builtins.tryEval (builtins.deepSeq value null)).success;
      # `1: ab`, a newline and `2: c`.
      text = "ab\nc\n";
      bytes = 10;
      lines = 2;
    in
    assert lib.all (holdsFor tiny) texts;
    assert lib.all (holdsFor wide) texts;
    assert lib.assertMsg (lib.all (
      text: text == "" || renderedSize text == lib.stringLength (rendered text)
    ) texts) "renderedSize: not the size of the text read_file prints";
    assert lib.assertMsg (renderedSize "" == 0) "renderedSize: an empty text has a size";
    assert lib.assertMsg (
      split { inherit lines bytes; } text == [ text ]
    ) "split: a text at both limits is cut";
    assert lib.assertMsg (
      split {
        inherit lines;
        bytes = bytes - 1;
      } text == [
        "ab\n"
        "c\n"
      ]
    ) "split: a text one byte over is not cut in two";
    assert lib.assertMsg (
      split {
        inherit bytes;
        lines = lines - 1;
      } text == [
        "ab\n"
        "c\n"
      ]
    ) "split: a text one line over is not cut in two";
    assert lib.assertMsg (throws (
      split {
        inherit lines;
        bytes = 4;
      } text
    )) "split: a line over the limit did not throw";
    true;
in
{
  inherit
    limits
    split
    renderedSize
    check
    ;
}
