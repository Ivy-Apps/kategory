# A catalog skill in agy's format. agy reads a SKILL.md as it is, so a skill
# stays the folder it is, unless its body is over the size agy cuts at.
{
  pkgs,
  lib,
  agents,
}:

let
  budget = import ../budget { inherit lib; };
  tools = import ./tools.nix;
  inherit (budget) limits;

  # name -> { path; source; holds; }, one entry of the flavor's placements.
  placement =
    name:
    {
      path = "skills/${name}";
    }
    // (
      if lib.stringLength (read name).body <= limits.skillBodyBytes - limits.growthBytes then
        {
          source = agents.skills.all.${name};
          holds = agents.holds.skill name;
        }
      else
        inParts name
    );

  # The skill's folder with its body moved into parts, each one `read_file`
  # call, and a short SKILL.md that names them.
  inParts =
    name:
    let
      parts = partsOf readLimits name;
      whole = (agents.holds.skill name).folder;
      ours = pkgs.linkFarm "${name}-parts" (
        {
          "SKILL.md" = pkgs.writeText "${name}-SKILL.md" (pointerText name (map (part: part.path) parts));
        }
        // lib.listToAttrs (
          map (part: lib.nameValuePair part.path (pkgs.writeText (baseNameOf part.path) part.text)) parts
        )
      );
    in
    {
      source = pkgs.runCommand "${name}-in-parts" { } ''
        cp -r ${agents.skills.all.${name}} "$out"
        chmod -R u+w "$out"
        cp -rL ${ours}/. "$out"
      '';
      holds.folder =
        whole
        // lib.listToAttrs (map (part: lib.nameValuePair part.path whole."SKILL.md") parts)
        // {
          # The pointer claims no text, and each part above claims the whole
          # SKILL.md: a later text check joins the parts and compares that.
          # Not `text` here: the manifest takes one text per source file, and
          # this file generates one pointer per skill.
          "SKILL.md" = agents.holds.noText;
        };
    };

  # [ { path = where in the skill's folder; text; } ], in reading order. The
  # zero keeps them in that order by name too.
  partsOf =
    max: name:
    lib.imap1 (number: text: {
      path = "references/FULL-${lib.fixedWidthNumber 2 number}.md";
      inherit text;
    }) (budget.split max (read name).body);

  readLimits = limits.read // {
    bytes = limits.read.bytes - limits.growthBytes;
  };

  # Agent Skills asks for paths relative to the skill's folder. agy loads a
  # part by its read tool, so the full path leaves nothing to resolve.
  # tools/relocate points it at the config folder.
  pointerText = name: paths: ''
    ---
    ${(read name).frontmatter}---

    # ${name}

    This skill is too long for one file, so its instructions are in the parts
    below. Read all of these parts in order before anything else, each with
    `${lib.head tools.read}`:

    ${lib.concatImapStringsSep "\n" (
      number: path: "${toString number}. `~/.claude/skills/${name}/${path}`"
    ) paths}

    Then follow them as this skill. The text the user wrote after the skill's
    name is its input, which the parts call `$ARGUMENTS`.
  '';

  # name -> { frontmatter; body; } of the skill's SKILL.md.
  read = name: parse (textOf name);
  textOf = name: builtins.readFile "${agents.skills.all.${name}}/SKILL.md";

  # Split at the first `---` line after the opening one. Every byte is kept: the
  # text is `---`, the frontmatter's lines, `---`, then the body. The skills
  # check (frontend/skills) holds every SKILL.md to both lines, so this needs
  # no fallback. Its twin: `split` in backends/opencode/codegen/skill-md.nix.
  parse =
    text:
    let
      lines = lib.drop 1 (lib.splitString "\n" text);
      close = lib.lists.findFirstIndex (line: line == "---") null lines;
    in
    {
      frontmatter = lib.concatLines (lib.take close lines);
      body = lib.concatStringsSep "\n" (lib.drop (close + 1) lines);
    };

  # Laws, over a made-up text and every catalog skill.
  check =
    let
      names = lib.attrNames agents.skills.all;
      isSplit = name: (placement name).source != agents.skills.all.${name};
      joins =
        max: name:
        lib.assertMsg (
          "---\n${(read name).frontmatter}---\n${lib.concatMapStrings (part: part.text) (partsOf max name)}"
          == textOf name
        ) "skill: the parts of ${name} do not join to its SKILL.md";
      # Every skill fits one part today, so these make several.
      small = {
        lines = 50;
        bytes = 4000;
      };
    in
    assert lib.assertMsg (
      parse "---\nname: a\n---\n\nb\n---\nc" == {
        frontmatter = "name: a\n";
        body = "\nb\n---\nc";
      }
    ) "skill: a rule in the body is taken for the frontmatter's end";
    assert lib.all (joins readLimits) names;
    assert lib.all (
      name:
      lib.assertMsg (lib.length (partsOf small name) > 1) "skill: small limits leave ${name} in one part"
      && joins small name
    ) (lib.filter isSplit names);
    # Not vacuous: check-config.sh fails where no skill is in parts.
    assert lib.all (
      name:
      lib.assertMsg (lib.all (
        part:
        (placement name).holds.folder.${part.path} or null == (agents.holds.skill name).folder."SKILL.md"
      ) (partsOf readLimits name)) "skill: a part of ${name} does not say what it holds"
    ) (lib.filter isSplit names);
    true;
in
{
  inherit placement read check;
}
