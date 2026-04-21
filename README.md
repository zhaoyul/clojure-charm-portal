# teamleader-tui

A Charm-based Clojure TUI for monitoring multiple projects and querying a teamleader agent.

## Run

```bash
clj -M:run
```

## Controls

- `j` / `k` or arrows: move selection
- `Enter` / `t`: ask for status
- `p`: ask for progress
- `b`: ask about blockers
- `n`: ask for next step
- `r`: refresh selected project
- `a`: refresh all projects
- `?`: toggle expanded help
- `q`: quit

## Notes

- Uses `charm.clj` for the real terminal UI loop and rendering
- Uses a mock agent by default; swap in your real LLM-backed teamleader agent in `teamleader-tui.agent`
