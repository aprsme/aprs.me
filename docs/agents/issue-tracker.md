# Issue tracker: Forgejo

Issues and specs for this repo live as Forgejo issues on git.mcintire.me, repo `graham/aprs.me` (owner `graham`). There is no `gh`/`glab` equivalent here — use the mounted Forgejo MCP tools (`mcp__forgejo_*`) for all operations.

## Conventions

All calls use `owner: "graham"`, `repo: "aprs.me"`. Numbers are per-repo issue indices (the `index` parameter), not database IDs.

Skills that generically say "the issue tracker" mean these MCP tools. If a skill hardcodes `gh` commands, translate them to the equivalents below — `gh` cannot reach git.mcintire.me.

- **Create an issue**: `mcp__forgejo_create_issue` — `title`, `body`, optional `labels` (names or IDs), `assignees`, `milestone`.
- **Read an issue**: `mcp__forgejo_get_issue_by_index` — `index`.
- **List issues**: `mcp__forgejo_list_repo_issues` — `state`, `labels`, `type` filters; paginate with `page`/`limit`.
- **Blocking**: `mcp__forgejo_add_issue_dependency` with `depends_on_index` (cross-repo via `depends_on_owner`/`depends_on_repo`); remove with `mcp__forgejo_remove_issue_dependency`. Inspect with `mcp__forgejo_list_issue_dependencies` / `mcp__forgejo_list_issue_dependents`. Where the dependency API is unavailable, fall back to a `Blocked by: #<n>, #<n>` line at the top of the child body. A ticket is unblocked when every blocker is closed.
- **Comment on an issue**: `mcp__forgejo_create_issue_comment` — `body`.
- **Apply / remove labels**: `mcp__forgejo_add_issue_labels` / `mcp__forgejo_remove_issue_labels`.
- **Close**: comment with `mcp__forgejo_create_issue_comment`, then `mcp__forgejo_issue_state_change` with `state: "closed"`.
- **Sub-issues**: no sub-issue tool is mounted; use `Part of #<parent>` at the top of the child body.

File issues only into this repo. Never file into other repos unless the user asks.

## Pull requests as a triage surface

**PRs as a request surface: no.** (Set to `yes` if this repo treats external PRs as feature requests; `/triage` reads this flag.) Forgejo shares one number space across issues and PRs, so a bare `#42` may be either — resolve with `mcp__forgejo_get_pull_request_by_index` first and fall back to `mcp__forgejo_get_issue_by_index`. PRs are listed via `mcp__forgejo_list_repo_pull_requests`, viewed via `mcp__forgejo_get_pull_request_by_index` / `mcp__forgejo_get_pull_request_diff`, and commented/labelled via `mcp__forgejo_create_issue_comment` / `mcp__forgejo_add_issue_labels` (PRs accept issue labels).

## When a skill says "publish to the issue tracker"

Create a Forgejo issue in `graham/aprs.me` via `mcp__forgejo_create_issue`.

## When a skill says "fetch the relevant ticket"

Read it via `mcp__forgejo_get_issue_by_index`.

## Wayfinding operations

Used by `/wayfinder`. The **map** is a single issue with **child** issues as tickets.

- **Map**: a single issue labelled `wayfinder:map`, holding the Notes / Decisions-so-far / Fog body.
- **Child ticket**: an issue with `Part of #<map>` at the top of its body. Labels: `wayfinder:<type>` (`research`/`prototype`/`grilling`/`task`). Once claimed, assign via `mcp__forgejo_update_issue` `assignees`.
- **Blocking**: see **Blocking** above.
- **Frontier query**: list the map's open children, drop any with an open blocker or an assignee; first in map order wins.
- **Claim**: assign the ticket to the driving dev — the session's first write.
- **Resolve**: comment the answer via `mcp__forgejo_create_issue_comment`, close via `mcp__forgejo_issue_state_change`, then append a context pointer (gist + link) to the map's Decisions-so-far.
