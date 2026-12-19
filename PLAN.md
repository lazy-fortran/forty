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
