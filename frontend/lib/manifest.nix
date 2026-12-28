# The manifest: which texts exist, which agent gets which, and which files each
# flavor installs, as one value of strings.
#
#   texts     - repo path -> { file; kind; }, kind markdown, skill or table (a
#               flat JSON of name -> text)
#   contexts  - name -> the repo paths of its texts, in the order it reads them
#   installed - flavor -> { configDir; everyAgent; preloads; files; }, `files`
#               being installed path -> { context = <name>; } or
#               { text = <repo path>; }
#
# The names: `lead/plain` and `lead/headless`, a session's lead; `role/<r>`, a
# subagent; `lead/<r>` and `lead/headless/<r>`, what a root session running as
# role <r> reads on top of `role/<r>`; `skill/<s>`, a skill's SKILL.md.
#
# A backend calls `manifest` with its flavors:
#
#   manifest [
#     {
#       <flavor> = {
#         configDir = "~/.claude"; # as the flavor's texts spell it
#         preloads = "message";    # or "file": a role's file holds its skills
#         everyAgent = [ ];        # `holds.text` values every agent gets
#         rows = [ { file = <built store path>; holds = <below>; } ];
#       };
#     }
#   ]
#
# and says what each file holds with one of `holds`:
#
#   (contents <profile>.instructions).lead          the lead's file
#   (contents <profile>.instructions).leadBeside.<r>  a role's lead file
#   (contents <profile>.instructions).roles.<r>     a role's file
#   skill <s>                    a placed skill folder: one row, its `file` the
#                                folder; `manifest` gives an entry per file,
#                                but for a `.nix` build source
#   text { source; file; }       a text no context holds, `source` a path of
#                                the backend's own: ./codegen/glossary.nix
#   noText                       no agent text: settings, a plugin
#
# Two values for one flavor, name, text or installed path throw. All of it is
# plain evaluation: no derivation is read back.
args@{
  pkgs,
  lib,
  # lib/instructions.nix.
  instructions,
  roles,
  # The roles that lead a flow.
  leadRoles,
  # name -> the catalog skill's folder, inside a source copied from skills/.
  skills,
  # The headless profile's instructions: a lead holding them is headless.
  headless,
  # The texts no backend places: [ { source; file; kind; } ].
  standing,
}:

let
  manifest =
    flavorSets:
    let
      flavors = union "flavor" (_: _: false) flavorSets;
      placed = lib.mapAttrs (_: flavor: lib.concatMap placements flavor.rows) flavors;
      all = lib.concatLists (lib.attrValues placed);
      everyAgent = lib.mapAttrs (_: flavor: map onlyText flavor.everyAgent) flavors;
      texts =
        map mkText standing
        ++ lib.concatLists (lib.attrValues everyAgent)
        ++ lib.concatMap (placement: placement.texts) all;
    in
    {
      texts = union "text" (a: b: a == b) (
        map (text: { ${text.key} = { inherit (text) file kind; }; }) texts
      );
      contexts = union "context" (a: b: a == b) (map (placement: placement.contexts) all);
      installed = lib.mapAttrs (
        name:
        { configDir, preloads, ... }:
        assert lib.assertOneOf "manifest: ${name}'s preloads" preloads [
          "file"
          "message"
        ];
        {
          inherit preloads;
          configDir = "${configDir}";
          everyAgent = map (text: text.key) everyAgent.${name};
          files = union "installed path" (a: b: a == b) (map (placement: placement.files) placed.${name});
        }
      ) flavors;
    };

  # A row as what it adds to the manifest, one per file it places. An attribute
  # name cannot hold string context, so the entry's value carries the built
  # file's: whatever takes the manifest's JSON has the files as inputs.
  placements =
    row:
    let
      file = "${row.file}";
      place = entry: contexts: texts: {
        files.${plain file} = lib.mapAttrs (_: lib.addContextFrom file) entry;
        inherit contexts texts;
      };
      cases = {
        context =
          { name, texts }:
          [ (place { context = name; } { ${name} = map (text: text.key) texts; } texts) ];
        text = text: [ (place { text = text.key; } { } [ text ]) ];
        folder =
          entries:
          lib.concatLists (
            lib.mapAttrsToList (
              path: holds:
              placements {
                file = "${file}/${path}";
                inherit holds;
              }
            ) entries
          );
        noText = _: [ ];
      };
      holds = row.holds or null;
      tags = if lib.isAttrs holds then lib.attrNames holds else [ ];
      tag = lib.head tags;
    in
    if lib.length tags == 1 && cases ? ${tag} then
      cases.${tag} holds.${tag}
    else
      throw "manifest: ${file} does not say what it holds: give its row a `holds`";

  onlyText = holds: holds.text or (throw "manifest: everyAgent takes `holds.text` values only");

  union =
    what: same:
    lib.foldl' (import ./merge.nix { inherit lib; } same (
      conflicts:
      "manifest: two values for one ${what}: ${lib.concatMapStringsSep ", " (c: c.key) conflicts}"
    )) { };

  # A sum, one attribute naming the case: `context` { name; texts; }, `text`,
  # `folder` (path in the folder -> holds) or `noText`.
  holds = {
    inherit contents skill;
    text = { source, file }: { text = markdown { inherit source file; }; };
    noText.noText = { };
  };

  contents =
    given:
    let
      isHeadless = lib.all (fragment: lib.elem fragment given.forLead) headless.forLead;
      context = name: texts: { context = { inherit name texts; }; };
    in
    {
      lead = context (if isHeadless then "lead/headless" else "lead/plain") (
        map markdown (instructions.ordered.lead given)
      );
      leadBeside = lib.mapAttrs (
        name: role:
        context (if isHeadless then "lead/headless/${name}" else "lead/${name}") (
          map markdown (instructions.ordered.leadBeside given role.instructions)
        )
      ) leadRoles;
      roles = lib.mapAttrs (
        name: role:
        context "role/${name}" (
          instructions.roleStart {
            texts = fragments: map markdown (instructions.ordered.role given fragments);
            preload = skillBody;
          } role
        )
      ) roles;
    };

  skill = name: {
    folder = lib.listToAttrs (
      map (
        file:
        let
          path = lib.removePrefix "${plain skills.${name}}/" (plain file);
        in
        lib.nameValuePair path (
          if path == "SKILL.md" then
            {
              context = {
                name = "skill/${name}";
                texts = [ (skillBody name) ];
              };
            }
          # Build source, such as deep-security's references.nix. That path is
          # the key of the text generated from it, which a role's file holds.
          else if lib.hasSuffix ".nix" path then
            holds.noText
          else
            { text = skillFile "markdown" name path; }
        )
      ) (lib.filesystem.listFilesRecursive skills.${name})
    );
  };

  skillBody = name: skillFile "skill" name "SKILL.md";

  # A skill's folder is <store object>/<path under skills/>.
  skillFile =
    kind: name: path:
    let
      inStore = lib.removePrefix "${builtins.storeDir}/" (plain skills.${name});
      inSkills = lib.concatStringsSep "/" (lib.tail (lib.splitString "/" inStore));
    in
    mkText {
      inherit kind;
      source = ../skills + "/${inSkills}/${path}";
      file = "${skills.${name}}/${path}";
    };

  # A fragment, or any { source; file; }.
  markdown =
    { source, file, ... }:
    mkText {
      inherit source file;
      kind = "markdown";
    };

  mkText =
    {
      source,
      file,
      kind,
    }:
    {
      key = keyOf source;
      file = "${file}";
      inherit kind;
    };

  # A file's path from the root of this repository.
  keyOf =
    path:
    let
      # The folder above frontend/. Not `../../.`: Deslop reads a folder as an
      # import, there of flake.nix.
      root = "${toString (dirOf (dirOf ../skills))}/";
      key = lib.removePrefix root (plain path);
    in
    if lib.hasPrefix root (plain path) && lib.pathIsRegularFile path then
      key
    else
      throw "manifest: ${plain path} is no file of this repository: give the text its `source`";

  # Without its string context, which an attribute name cannot hold.
  plain = path: builtins.unsafeDiscardStringContext (toString path);

  # Laws, over a made-up role, skill and flavor.
  check =
    let
      throws = import ./throws.nix;
      fragment =
        layer: source:
        instructions.mkFragment {
          inherit layer source;
          file = built;
        };
      built = builtins.toFile "built.md" "built";
      agent = fragment "agent" ../instructions/agent.md;
      lead = fragment "role" ../instructions/lead.md;
      checks = fragment "topic" ../instructions/topics/checks.md;
      common = fragment "context" ../roles/shared/common.md;
      own = fragment "role" ../roles/checker/role.md;
      headlessLead = fragment "context" ../profiles/headless/lead.md;

      skillSource = lib.fileset.toSource {
        root = ../skills;
        fileset = lib.fileset.unions [
          ../skills/custom/deep-security/SKILL.md
          ../skills/custom/deep-security/references.nix
          ../skills/custom/deep-security/references/auth.md
        ];
      };
      roles = {
        alpha = {
          instructions = [
            checks
            own
          ];
          skills = [ "demo" ];
        };
      };
      made = import ./manifest.nix (
        args
        // {
          inherit roles;
          leadRoles = roles;
          skills.demo = "${skillSource}/custom/deep-security";
          headless = instructions.mkInstructions { forLead = [ headlessLead ]; };
          standing = [
            {
              source = ../flows/steps.nix;
              file = built;
              kind = "table";
            }
          ];
        }
      );

      profile =
        extraLead:
        made.holds.contents (
          instructions.mkInstructions {
            forAll = [ agent ];
            forLead = [
              checks
              lead
            ]
            ++ extraLead;
            forRole = [ common ];
          }
        );
      plainProfile = profile [ ];
      headlessProfile = profile [ headlessLead ];
      flavor = rows: {
        configDir = "~/.demo";
        preloads = "file";
        everyAgent = [
          (made.holds.text {
            source = ../instructions/topics/glossary.md;
            file = built;
          })
        ];
        inherit rows;
      };
      demo = rows: made.manifest [ { demo = flavor rows; } ];
      row = file: holds: { inherit file holds; };

      markdownText = {
        file = built;
        kind = "markdown";
      };
      skillKey = "frontend/skills/custom/deep-security";
      whole = demo [
        (row "/demo/lead.md" plainProfile.lead)
        (row "/demo/lead/alpha.md" plainProfile.leadBeside.alpha)
        (row "/demo/agents/alpha.md" plainProfile.roles.alpha)
        (row "/demo/skills/demo" (made.holds.skill "demo"))
        (row "/demo/settings.json" made.holds.noText)
      ];
    in
    assert lib.assertMsg (
      whole.contexts == {
        "lead/plain" = [
          "frontend/instructions/agent.md"
          "frontend/instructions/lead.md"
          "frontend/instructions/topics/checks.md"
        ];
        "lead/alpha" = [ "frontend/instructions/lead.md" ];
        "role/alpha" = [
          "frontend/instructions/agent.md"
          "frontend/roles/shared/common.md"
          "frontend/roles/checker/role.md"
          "frontend/instructions/topics/checks.md"
          "${skillKey}/SKILL.md"
        ];
        "skill/demo" = [ "${skillKey}/SKILL.md" ];
      }
    ) "manifest: a context does not hold its texts in the order the agent reads them";
    assert lib.assertMsg
      (
        whole.installed == {
          demo = {
            configDir = "~/.demo";
            preloads = "file";
            everyAgent = [ "frontend/instructions/topics/glossary.md" ];
            files = {
              "/demo/lead.md".context = "lead/plain";
              "/demo/lead/alpha.md".context = "lead/alpha";
              "/demo/agents/alpha.md".context = "role/alpha";
              "/demo/skills/demo/SKILL.md".context = "skill/demo";
              "/demo/skills/demo/references/auth.md".text = "${skillKey}/references/auth.md";
            };
          };
        }
      )
      "manifest: a flavor's files are not the ones its rows place, or a file without text is among them";
    assert lib.assertMsg (
      whole.texts == {
        "frontend/instructions/agent.md" = markdownText;
        "frontend/instructions/lead.md" = markdownText;
        "frontend/instructions/topics/checks.md" = markdownText;
        "frontend/instructions/topics/glossary.md" = markdownText;
        "frontend/roles/shared/common.md" = markdownText;
        "frontend/roles/checker/role.md" = markdownText;
        "frontend/flows/steps.nix" = {
          file = built;
          kind = "table";
        };
        "${skillKey}/SKILL.md" = {
          file = "${skillSource}/custom/deep-security/SKILL.md";
          kind = "skill";
        };
        "${skillKey}/references/auth.md" = {
          file = "${skillSource}/custom/deep-security/references/auth.md";
          kind = "markdown";
        };
      }
    ) "manifest: a text is missing, or lost its built file or kind";
    assert lib.assertMsg (
      (demo [
        (row "/demo/lead.md" headlessProfile.lead)
        (row "/demo/lead/alpha.md" headlessProfile.leadBeside.alpha)
      ]).contexts == {
        "lead/headless" = [
          "frontend/instructions/agent.md"
          "frontend/profiles/headless/lead.md"
          "frontend/instructions/lead.md"
          "frontend/instructions/topics/checks.md"
        ];
        "lead/headless/alpha" = [
          "frontend/profiles/headless/lead.md"
          "frontend/instructions/lead.md"
        ];
      }
    ) "manifest: a lead holding the headless profile's text is not named headless";
    assert lib.assertMsg (builtins.hasContext
      (demo [ (row built plainProfile.lead) ]).installed.demo.files.${plain built}.context
    ) "manifest: an installed file is no input of what takes the manifest";
    assert lib.assertMsg (throws (
      made.manifest [
        { demo = flavor [ ]; }
        { demo = flavor [ ]; }
      ]
    )) "manifest: a flavor name given twice passed";
    assert lib.assertMsg (throws (demo [
      (row "/demo/lead.md" plainProfile.lead)
      (row "/demo/other.md" (made.holds.contents (instructions.mkInstructions { })).lead)
    ])) "manifest: one name with two lists passed";
    assert lib.assertMsg (throws (demo [
      (row "/demo/lead.md" plainProfile.lead)
      (row "/demo/lead.md" plainProfile.roles.alpha)
    ])) "manifest: one installed path holding two things passed";
    assert lib.assertMsg (throws (demo [
      (row "/demo/x.md" (
        made.holds.text {
          source = built;
          file = built;
        }
      ))
    ])) "manifest: a text whose source is outside the repository passed";
    assert lib.assertMsg (throws (demo [
      (row "/demo/x.md" (
        made.holds.text {
          source = "${toString ../skills}/missing.md";
          file = built;
        }
      ))
    ])) "manifest: a text whose source is no file passed";
    assert lib.assertMsg (throws (demo [
      { file = "/demo/x.md"; }
    ])) "manifest: a row without `holds` passed";
    assert lib.assertMsg (throws (demo [
      (row "/demo/x.md" null)
    ])) "manifest: a row whose `holds` is null passed";
    pkgs.writeText "manifest-check" "";
in
{
  inherit manifest holds check;
}
