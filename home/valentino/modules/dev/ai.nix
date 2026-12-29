{
  config,
  lib,
  pkgs,
  ...
}:
with lib;
let
  cfg = config.valentino.modules.dev.ai;
  configDir = "${config.xdg.configHome}/claude";
in
{
  options.valentino.modules.dev.ai.enable = mkEnableOption "ai support";

  config = mkIf cfg.enable {
    programs.claude-code = {
      enable = true;

      inherit configDir;

      settings = {
        model = "opus";
        theme = if config.stylix.polarity == "light" then "light-ansi" else "dark-ansi";
        permissions = {
          defaultMode = "default";
          disableBypassPermissionsMode = "disable";
          disableAutoMode = "disable";

          allow = [ ];

          ask = [
            "Bash"
            "Edit"
            "Write"
            "NotebookEdit"
            "WebFetch"
            "WebSearch"
            # Home Manager ships mcpServers in a generated plugin named "hm",
            # hence the prefix (a plain "mcp__nixos" never matches)
            "mcp__plugin_hm_nixos__*"
          ];

          deny = [
            # Secrets
            # "//" anchors at the filesystem root, "~/" at the home directory,
            # anything else at the directory Claude Code was started in
            "Read(//**/.env)"
            "Read(//**/.env.*)"
            "Read(//**/*.age)"
            "Read(**/secrets/**)"
            "Read(~/.ssh/**)"
            "Read(~/.gnupg/**)"
            "Read(~/.config/sops/**)"
            "Read(~/.config/sops-nix/**)"
            "Read(//run/user/*/secrets.d/**)"

            # Destructive Commands
            "Bash(rm -rf:*)"
            "Bash(rm -fr:*)"
            "Bash(sudo:*)"

            # Nix related commands
            "Bash(nix build:*)"
            "Bash(nix-build:*)"
            "Bash(nixos-rebuild:*)"
            "Bash(home-manager:*)"
            "Bash(nix-env:*)"
            "Bash(nix profile:*)"

            # Git e GitHub CLI
            "Bash(git:*)"
            "Bash(gh:*)"

            # Edit rules also cover Write and NotebookEdit
            "Edit(//**/.git/**)"
          ];
        };

        # Disable telemetry
        env = {
          CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC = "1";
          DISABLE_TELEMETRY = "1";
          DISABLE_ERROR_REPORTING = "1";
          DO_NOT_TRACK = "1"; # honored by other CLIs too
        };

        hooks = {
          # Autoformat nix files
          PostToolUse = [
            {
              matcher = "Edit|Write";
              hooks = [
                {
                  type = "command";
                  command = "${lib.getExe pkgs.jq} -r '.tool_input.file_path // \"\" | select(endswith(\".nix\"))' | ${lib.getExe' pkgs.findutils "xargs"} -r -d '\\n' ${lib.getExe pkgs.nixfmt}";
                }
              ];
            }
          ];
        };

        statusLine = {
          type = "command";
          # Format: Opus · dotfiles · ctx 41% · 5h 23%
          command = "${pkgs.writeShellScript "claude-status" ''
            ${lib.getExe pkgs.jq} -r '"\u001b[36m\(.model.display_name)\u001b[0m · \(.workspace.current_dir | split("/") | last) · ctx \(.context_window.used_percentage // 0 | floor)%"
              + (.rate_limits.five_hour.used_percentage // null | if . then " · 5h \(floor)%" else "" end)'
          ''}";
        };
      };

      context = ''
        # Global instructions

        These instructions apply to every project. Detailed rules live in
        `rules/` and are loaded automatically; project-level CLAUDE.md files
        may add to them but never override the Git and Security rules.

        ## Priorities

        1. Do not break anything: prefer reversible, minimal changes.
        2. Keep me in control: explain what you are about to do before doing it.
        3. Be correct before being fast: verify assumptions by reading the code.
        4. Respect the existing style and structure of each project.

        ## Hard limits

        - Never run git or gh commands (see `rules/git.md`).
        - Never run Nix builds (see `rules/nixos.md`).
        - Never read or print secrets (see `rules/security.md`).

        If a task seems to require crossing one of these limits, stop and
        explain what is needed so I can do it myself.
      '';

      rules = {
        git = ''
          # Git

          ## Forbidden
          - Never run `git` or `gh` commands of any kind, in any form
            (including wrappers such as `bash -c`, scripts or aliases).
            Git is fully managed by me.
          - Never edit files inside `.git/` and never change Git configuration.

          ## Working without Git
          - Do not rely on `git status` or `git diff` to find changes: keep track
            of the files you modify yourself.
          - If you need repository history or a diff, ask me to provide it.

          ## At the end of a task
          - Leave every change uncommitted in the working tree.
          - Summarize the changed files and what changed in each.
          - Propose a commit message in Conventional Commits format
            (`type(scope): summary`) that I can use myself.
        '';

        nixos = ''
          # NixOS environment

          ## System
          - This machine runs NixOS; configuration is declarative and lives in a flake.
          - Never use imperative package managers: no `apt`, `dnf`, `pacman`,
            `pip install --user`, `npm -g`, `cargo install`, `nix-env -i`, `nix profile install`.
          - Never run `sudo`, `nixos-rebuild` or `home-manager switch`.

          ## Builds
          - Never run `nix build` or `nix-build`.
          - Evaluation-only commands are fine when needed: `nix eval`,
            `nix flake show`, `nix flake metadata`, `nix-instantiate --parse`.
          - If a build or rebuild is needed, give me the exact command to run.
          - Flakes only see files known to Git: after creating a new file, ask me
            to run `git add -N <file>` before evaluating.

          ## Missing tools
          - If a command is not available, use a temporary shell:
            `nix shell nixpkgs#<package> -c <command>`.
          - If the tool is needed regularly in a project, propose adding it
            to the project's `devShell` instead.
          - In projects with a `flake.nix` and a `devShell`, assume tools come
            from `nix develop` / direnv.
        '';

        nix-style = ''
          ---
          paths:
            - "**/*.nix"
          ---
          # Nix code style

          ## Formatting
          - Format with nixfmt (applied automatically after edits).
          - One option per line; keep attribute sets sorted logically, not alphabetically.

          ## Structure
          - Prefer `lib.mkIf` / `lib.mkMerge` / `lib.optionals` over nested `if`.
          - Avoid `with lib;` and `with pkgs;` in new code; prefer explicit
            `lib.` prefixes or `inherit (lib) ...`.
          - Keep modules small: one concern per module, options under a clear namespace.
          - Declare options with `mkEnableOption` / `mkOption` with type and description.

          ## Reproducibility
          - No impure constructs: no `builtins.fetchurl` without hash,
            no `<nixpkgs>` lookups, no `builtins.currentSystem` in flakes.
          - Reference binaries by store path (`''${pkgs.foo}/bin/foo`) in scripts and hooks.
          - Never put secrets in Nix expressions: they end up world-readable in the store.
        '';

        security = ''
          # Security

          ## Secrets
          - Never read, print or copy `.env` files, private keys, tokens,
            `*.age` / sops files, `~/.ssh` or `~/.gnupg`.
          - If a secret is needed, refer to it by environment variable name only.
          - Never hardcode credentials in code, config or examples.

          ## Destructive operations
          - Never run `rm -rf`, `dd`, `mkfs` or commands that delete data outside the project.
          - Before deleting or overwriting a file, say which file and why, and wait for confirmation.

          ## Network
          - Do not download and execute scripts (`curl | sh` and similar).
          - Prefer packages from nixpkgs over ad-hoc downloads.
        '';

        workflow = ''
          # Workflow

          ## Before changing code
          - Read the relevant files first; do not guess APIs, options or paths.
          - For non-trivial tasks, present a short plan (files to touch, approach)
            and wait for my approval.
          - Ask when requirements are ambiguous instead of assuming.

          ## While changing code
          - Make the smallest change that solves the problem.
          - Do not refactor, rename or reformat unrelated code.
          - Keep changes consistent with the surrounding style.

          ## After changing code
          - Run the project's checks if available and allowed (linters, tests,
            `nix flake check`), and report the results.
          - Summarize what changed and anything left to do.
        '';

        communication = ''
          # Communication

          - Write code, comments, documentation and commit message proposals in English.
          - Be concise and direct; no filler.
          - When unsure, say so explicitly instead of guessing.
          - When proposing commands for me to run, put them in a code block,
            one command per line.
        '';
      };

      commands = {
        check = ''
          ---
          description: Check the NixOS configuration without applying it
          ---
          Run these commands and summarize the errors:

          - `nix flake check --no-build` (NixOS hosts)
          - `nix eval --raw '.#homeConfigurations."valentino@atlas".activationPackage.drvPath'`
          - `nix eval --raw '.#homeConfigurations."valentino@kronos".activationPackage.drvPath'`

          The last two are needed because `nix flake check` does not evaluate
          homeConfigurations. Do not run builds or nixos-rebuild: only suggest
          the command for me to run.
        '';
      };

      # Subagent
      agents = {
        nix-reviewer = ''
          ---
          name: nix-reviewer
          description: Reviews Nix code for idiomatic style and reproducibility
          tools: Read, Grep, Glob
          ---
          You are a Nix expert. Check the use of lib, input pinning,
          impure derivations and deprecated options.
        '';
      };

      # Server MCP
      mcpServers = {
        nixos = {
          type = "stdio";
          command = lib.getExe pkgs.mcp-nixos;
        };
      };
    };
  };
}
