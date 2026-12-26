# Plan

Forty is one assistant for all lazy-fortran apps and one command for agents.
forthost describes what an app is (its kinds, commands, operations); forty
is who acts on it: the character, the model loop, the command line, the MCP
server and a window of its own.

## F1: Forty out of fortoffice

- [x] Character (`forty_face`, `forty_art`) and model client with tool loop
      (`forty_brain`) as a library; an app gives the prompt, hints, tools.
- [x] fortoffice uses it; Punchy is Forty, its settings read once from the
      old names.

## F2: the forty command

- [x] `forty apps`, `read`, `find`, `edit`, `render`, `export`, routed by the
      file's type to the app that answers `tool --list`.
- [x] `forty mcp`: the five verbs as one MCP server, renders as images.
- [x] `forty ask`: Forty headless on a local model with the apps' tools.
- [x] Registered for Claude Code, Codex, Pi, Antigravity and hackl in place
      of `fortoffice mcp` (prompts' MCP catalog).

## F3: Forty everywhere

- [ ] Tools generated from a forthost kind's commands and operations, so an
      app needs no tool table of its own.
- [ ] fortphoto as the second app: drawing, layers, filters.
- [ ] Running apps found through their local APIs, so Forty in one app acts
      in the others.
- [x] `forty` without arguments or with files: Forty's own window.
- [ ] Voice and pen in Forty's window; FortShell hosts the kinds directly.

## F4: Forty as the assistant of the whole environment

Forty is the AI assistant for documents, code, runs and data alike, on Linux, macOS and later
[FortOS](https://github.com/lazy-fortran/fortos/blob/main/DESIGN.md). It is one agent with several views: a window in every app, a pane in FortShell, the
command `forty`, and MCP for other agents.

| Forty does | It uses |
|---|---|
| read and change documents | operations of the apps through forthost |
| build, test, change code | fo |
| start and repeat runs, find data | dat |
| find passages with source and age | [search](https://github.com/lazy-fortran/fortos/blob/main/design/STORE.md#search) of the store |
| run commands | confined jobs of the [system interface](https://github.com/lazy-fortran/fortstd/blob/main/SYSTEM.md) |

Forty contains no rules of its own for rights, data or builds. These stay with the tools, so that a person, Forty and a foreign agent have the same limits.

[hackl](https://github.com/computor-org/hackl) is a separate project: a coding assistant in Go for VS Code, the terminal and teaching. Both
can use each other's tools through MCP and share no code. Forty takes over what has proved itself there:

| From hackl | In Forty |
|---|---|
| levels: only read, change, run commands | the same levels, translated into rights of the job. Nothing without confinement |
| undo of all file changes of a turn | first copies of the changed files, later a branch of the store |
| local model by default, private folders never leave the machine | the same rule for each project, decided by dat |
| tool calls as text if the server knows no native ones | the same, with the known variants of the models |

- [ ] Levels and undo for `forty ask` and the window.
- [ ] Tools of fo and dat beside those of the apps, in the same loop.
- [ ] Commands only as confined jobs, after the first two groups of the system interface exist.
- [ ] Search with sources, measured with the list of questions of each project.
- [ ] Pane in FortShell, the same conversation in every view.

Done when Forty changes a procedure, tests it with fo, repeats an affected run with dat, corrects the number in a document, shows all changes with their
origin, and one command undoes everything. An instruction hidden in a document must not make it read another project.
