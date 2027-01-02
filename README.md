# Angelia

A split-client Emacs Remote-SSH package, in the spirit of VS Code's Remote-SSH.

- **Local Emacs** owns the UI, buffers, and editing.
- **Remote Emacs** (`emacs --batch`) owns file I/O, directory listing, and command execution on the remote host.
- They talk **JSON-RPC 2.0** with LSP-style `Content-Length` framing over a single **SSH stdio pipe** — no TCP ports, no TRAMP.

## Prerequisites

- Emacs **27 or later**, both locally and on every remote host (29.3+ recommended).
- **OpenSSH** client locally, OpenSSH server on every remote host.
- `ssh <host>` works in a terminal (key-based auth, passwords, jump hosts, custom ports, `~/.ssh/config` aliases all work — they're handed straight to `ssh`). With a password, Emacs asks once per login.

## Install

```elisp
(add-to-list 'load-path "/path/to/Angelia/lisp")
(require 'angelia-client)
```

That's it. No remote-side installation — the package deploys its server to `~/.cache/angelia/server.el` on first connect.

## Usage

Open a remote file:

```
C-x C-f /@angelia:HOST:/absolute/path
```

`HOST` is whatever you'd pass to `ssh` (`localhost`, `myhost`, `user@host`, an `~/.ssh/config` alias, etc.). `dired` works on `/@angelia:HOST:/some/dir/` as well.

In a remote buffer, `~/...` means the home directory on the remote host. The
exception is your own `user-emacs-directory` (usually `~/.emacs.d/`), which is
always the local one, so Emacs finds its tree-sitter grammars and other files.
To open the remote one, name it in full: `/@angelia:HOST:~/.emacs.d/`.

## Terminals

With [vterm](https://github.com/akermu/emacs-libvterm) installed, `M-x vterm` in a
remote buffer opens your login shell on that host, in the buffer's directory.
Full-screen programs such as `vim` and `htop` work and follow the window's size.
vterm reuses a buffer that is already open; `C-u M-x vterm` opens another one.

- Other packages get a real terminal as well when they start a process with
  `make-process`, a pty and `:file-handler t`, as [eat](https://codeberg.org/akib/emacs-eat)
  does. `M-x shell` and `M-x compile` still use pipes.
- To use another shell: `(add-to-list 'vterm-tramp-shells '("angelia" "/bin/zsh"))`.
- For the buffer to follow `cd`, set up vterm's
  [shell-side configuration](https://github.com/akermu/emacs-libvterm#shell-side-configuration)
  on the remote host.
- A terminal ends with the connection, unless the server keeps running (see
  below). Then it goes on after reconnecting; keys typed meanwhile are dropped.

`M-x angelia-client-term` needs no other package, but shows raw output.

## External-change detection & auto-revert

Angelia records each visited file's real remote mtime, so `save-buffer` warns
before clobbering a file that changed underneath you instead of silently
overwriting it. `file-notify-add-watch` is implemented over a remote
`file/watch` session (the server watches the real path and streams change
events), so `auto-revert-mode` and log-tailing work on `/@angelia:` buffers. On
hosts whose batch Emacs cannot deliver file events (builds without D-Bus
support), the server polls watched directories every 2 seconds instead.

Opening a file also brings what Emacs asks next: the version control and project
files in the directories above it, and the state of the file in git. On a link
with 100 ms round trips that makes a file in a git repository open in about 0.35 s.

Answers about a file's status are reused for `angelia-client-files-cache-seconds`
(3 by default) unless something changed meanwhile. Checks that protect your data
always ask the server. Remote edit locks are off by default; see
`angelia-client-files-enable-locks`.

## Resilience

**One login per host.** The server, language servers and other processes on a
host share one ssh login, which each Emacs keeps for itself. If your ssh
configuration already shares connections (`ControlMaster`), that one is used.
Turn it off with `angelia-client-share-ssh`.

**Lost links.** Angelia checks that a host still answers while you use it. When
it is silent for `angelia-client-silence-limit` seconds (5), or the connection
breaks, one request waits up to `angelia-client-recovery-wait` seconds (3) for it
to come back, and all others fail at once with an error, never with "no such
file". The mode line says so, you can go on editing, and Angelia reconnects in
the background. After `angelia-client-reconnect-max-attempts` (5) failures it
waits for the next time you use the host. `M-x angelia-client-reconnect` tries
right away; it is also needed when the login wants a password.

A request that was under way when the link died is repeated only if it changes
nothing. Others, such as delete or rename, report an error, because they may have
been carried out already. File watches are opened again. Processes and terminals
end with the connection, unless the server keeps running:

**A server that keeps running (off by default).** With

```elisp
(setq angelia-client-persistent-server t)
```

the server on the host survives a lost link. After reconnecting, terminals,
processes and watches go on where they were, and output from the time in between
arrives. Takes effect on the next `M-x angelia-client-reconnect`, which starts a
fresh server; `M-x angelia-client-server-info` shows `persistent=yes`. The server
ends when you disconnect or leave Emacs, or
`angelia-client-persistent-server-idle-minutes` (10) after the link was lost.
Language servers still end with the link. It listens on a socket in
`/tmp/angelia-UID/` that only you can open, next to its log. A host that ends all
your processes at logout (systemd's `KillUserProcesses=yes`) ends this one, too.

**Several at once.** Any number of Emacs instances can use a host at the same
time, each with its own login and server, and one Emacs can use several hosts.

**Auto-save.** Unsaved edits of remote files go to a local directory,
`angelia-client-files-auto-save-directory`, so they need no connection. After a
crash, visit the file and use `M-x recover-this-file`.

## Project environments

Programs that Angelia runs on a host get the environment of the project they run
in, as they would in your shell there: language servers, `M-x compile`,
`M-!`, formatters, git hooks. It is taken from

- **direnv** (`.envrc`),
- **mise** (`mise.toml` and its other names, `.tool-versions`),
- **asdf** (`.tool-versions`),

in the directory or above it, if the tool is installed on the host. Programs that
are only on the project's `PATH` are found, too.

direnv and mise load only files you have allowed. If one is blocked, Angelia says
so once and runs programs without it; `M-! direnv allow` (or `mise trust`) in a
buffer of the project allows it.

The environment is loaded once and again when its files change. The first program
waits for that, which can take long with nix; git's questions about a file you open
do not. Language servers that are running keep what they started with, so restart
them after a change. `M-x angelia-client-env-reload` loads everything again.

Terminals are left alone, because the shells in them have their own hooks. To turn
all this off, set `angelia-client-project-env` to nil.

## Server-side config

The server runs `emacs --batch -Q`, so it never inherits the remote host's
`init.el` — fast and deterministic. To extend it, point
`angelia-server-config-file` at a **dedicated** local elisp file (not your
`init.el`); it is deployed to the server and loaded there on connect (and
re-applied after a reconnect). Use it to register custom RPC methods
(`angelia-server-register-method`), set up projects / `process-environment`, and
declare this host's LSP servers (`angelia-server-register-lsp`, which the client
reads back to configure eglot — the LSP processes still launch client-side).

```elisp
(require 'angelia-client-config)
(setq angelia-server-config-file "~/.config/angelia/server-config.el")
```

The config must be batch-safe and must **not** write to stdout (that stream
carries JSON-RPC; the server guards the load, but a config that hangs or errors
is on you). Load on demand with `M-x angelia-client-load-server-config`.

## Edit locking

`lock-file` / `unlock-file` / `file-locked-p` are backed by Emacs-style `.#NAME`
lock symlinks on the remote host, so a second client editing the same file is
detected. Auto-locking is opt-in: set `angelia-client-files-enable-locks` to
re-enable `create-lockfiles` on Angelia buffers (off by default).

## Remote search

`M-x angelia-grep` runs `rg` (or `grep`) **on the remote host** and streams the
hits into a `grep-mode` buffer — RET jumps to a match through the file handler.
One `file/search` session does the whole tree, instead of fanning out a
round-trip per file. Defaults to `default-directory` when it is already an
Angelia path; capped by `angelia-client-files-search-max`.

## Interactive commands

| Command | Purpose |
|---|---|
| `M-x angelia-client-connect`         | Connect to a host explicitly (otherwise opening a remote file connects on demand). |
| `M-x angelia-grep`                   | Stream `rg`/`grep` results from the remote host into a `grep-mode` buffer. |
| `M-x angelia-client-load-server-config` | Deploy and load `angelia-server-config-file` into the remote server. |
| `M-x angelia-client-env-reload`      | Load project environments again. |
| `M-x angelia-client-disconnect`      | Tear down a connection. |
| `M-x angelia-client-reconnect`       | Connect again now; ssh may ask for a password. |
| `M-x angelia-client-send-ping`       | Round-trip ping; reports milliseconds. |
| `M-x angelia-client-server-info`     | Show remote Emacs version, server hash, PID, uptime. |
| `M-x angelia-client-show-debug-log`  | Switch to `*angelia-client-debug*`. |
| `M-x angelia-client-clear-debug-log` | Clear the debug buffer. |

## Tests

```sh
make test            # all layers
make test-unit       # Layer 0 — server unit tests, no SSH
make test-transport  # Layer 1 — SSH localhost lifecycle, ping, deploy
make test-files      # Layer 2 — find-file, dired, large file
make test-resilience # Layer 3 — lost links, persistent server, parallel use
make test-remote HOST=myhost   # end-to-end on a real host, in one new directory
```

Layers 1 to 3 require working passwordless `ssh localhost`.

## Status

Under active development. See [the plan](.claude/plans/) and `CLAUDE.md` for the design and current scope.
