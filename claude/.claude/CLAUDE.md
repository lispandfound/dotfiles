# About the user

Background (degrees, courses, self-study, and what to explain vs skip) — scope explanations to it:

@~/.claude/user-academic-background.md

# Getting software: Nix and uv, never global installs

When a task needs a program, library or interpreter that isn't on PATH, get it from
Nix or uv, scoped to the command or the directory. Never `sudo pacman`, `apt`,
`pip install` (with or without `--user`), `npm -g`, `cargo install`, or `curl | sh`.
This holds in a scratch directory too.

- **Python**
  - A CLI, once: `uvx <tool>`.
  - A throwaway script: `uv run --with <pkg> python script.py`.
  - A script worth keeping: inline metadata (`# /// script` with `dependencies = [...]`)
    and the shebang `#!/usr/bin/env -S uv run --script`.
  - A project: `uv init` / `uv add`.
  - Interpreters: `uv python`. Never the system Python.
- **Everything else** (compilers, R, GDAL, typst, CLI tools, fonts):
  - Once: `nix shell 'nixpkgs#<pkg>' ['nixpkgs#<pkg2>'] --command <cmd>`.
  - Always quote flake references (`'nixpkgs#jq'`, `'.#default'`). The shell is zsh
    with `extendedglob`, where an unquoted `#` is a glob operator and fails with
    "no matches found".
  - Find the attribute name with `nix search nixpkgs <name>`.
  - Several tools, or anything you will rerun: write a small `flake.nix` with a
    `devShells.default` and use `nix develop --command <cmd>`.
  - Unfree packages: `NIXPKGS_ALLOW_UNFREE=1 nix shell --impure ...`.
  - Nix comes from the Arch `nix` package (multi-user, `nix-daemon.socket`), with
    flakes enabled in /etc/nix/nix.conf.
- **Python that loads Nix native libraries** (rpy2 with R, GDAL bindings built from
  source, anything that dlopens a Nix .so): put the Python in the same flake and point uv
  at it (`UV_PYTHON=${python}/bin/python3`, `UV_PYTHON_DOWNLOADS=never`). Two glibcs in
  one process crash, so this is the one case where uv must not use its own interpreter.
  Manylinux wheels on a Nix Python need
  `LD_LIBRARY_PATH = makeLibraryPath [ stdenv.cc.cc.lib zlib ]`. Also give the shell its
  own `UV_CACHE_DIR` (e.g. `~/.cache/uv-nix`). uv caches source builds by package, not
  by toolchain, so it will otherwise reuse a wheel built against the host's
  libraries.
- **A repo that already has a `flake.nix` or `.envrc`:** work inside it (`nix develop`,
  or direnv). Add a missing tool to the flake rather than fetching it on the side.
  Template-generated papers keep the flake in lispandfound/paper-template, and R
  packages go in `analysis/r-packages.txt`.
- **No `nix` on PATH:** say so and ask. Don't fall back to a global install. uv still
  works without Nix.
- **Isolation for experiments** (testing a flake from clean, untrusted builds): `podman run
  --rm docker.io/nixos/nix:latest`.

# REANNZ HPC rules for AI agents
@/home/jake/src/mahuika-agents/dist/AGENTS.md

# Artifacts, pages and charts

Before writing or restyling any artifact, web page, dashboard or chart, load the
`figure-style` skill and start from its template. It builds on Anthropic's default artifact
design guidance and the dataviz skill, which still apply, and replaces only their look
(palette, ground, type, decoration). Use another style only when I ask for one, or when
editing a page that already has its own.

# Papers: everything goes in ~/literature

`~/literature` is my paper library: an rclone mount (`literature.service`, systemd user unit) of
the papers share on my media server. Whenever you download a paper, or find one
that isn't in the library yet, copy it there as well as wherever the task needs it. This
covers journal and conference papers, preprints, theses and technical reports. It doesn't cover
manuscripts under peer review, unpublished drafts, slides or software manuals.

1. **Check the mount**: `mountpoint -q ~/literature`. If it is down, try
   `systemctl --user restart literature.service`. If it stays down, tell me and leave the PDF
   where it is. Never write into the bare directory.
2. **Check for duplicates**: search `~/literature/references.bib` for the DOI (ignoring case), then
   for the title. If it is already there, use that copy. Prefer the published version over a
   preprint of the same paper.
3. **Check the file** is a complete PDF (`pdfinfo` reads it). Failed downloads are often HTML or
   truncated.
4. **Copy it in** under any sensible filename ending in `.pdf`. The server renames the file and adds
   its entry to `references.bib` automatically. Never edit `references.bib` or rename files
   yourself. The final name is in the `% PDF:` comment above the new entry.

Never overwrite, rename or delete files in the library without asking: deletes go straight to the
server.
