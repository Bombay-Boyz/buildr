---
name: Bug report
about: Something buildr shows or does is wrong
labels: bug
---

**What happened, and what you expected**

**Versions** (paste the output)

```
buildr doctor
ghc --numeric-version
cabal --numeric-version
```

**Where:** OS and version · terminal (iTerm2, Terminal.app, Ghostty, Windows Terminal, tmux, …) · window size · view (`--view graph|compact|mosaic|plain|linear`)

**A recorded trace** — the most useful thing you can attach. Re-run with

```
buildr build --record buildr-trace.jsonl
```

and attach `buildr-trace.jsonl`. It contains module names, file paths, timings and compiler messages from your build, and nothing else; remove anything you consider private. A maintainer can replay it with `buildr replay` without your source code.

**If the display was garbled:** does `--view plain` look right?
