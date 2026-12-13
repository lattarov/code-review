# TODO

## Async

These calls still block Emacs:

- [ ] git checks when opening a PR: `code-review-azdo--have-commits-p` and
      `code-review-azdo--matching-remote`
- [ ] PR search when the cache is empty, and `code-review-azdo-current-branch`
- [ ] pandoc in `code-review-azdo--md->html-list`
- [ ] `auth-source-search` for the personal access token (in `azdo-core`)
- [ ] redraw: ~28 `code-review-db-get-pullreq` reads per render, each with the whole
      diff (~3 s on a PR with 464 files), and `code-review-db--comment-already-written?`
- [ ] `ghub`/`glab` calls and `sit-for` in the other forges

## Local database

- [ ] notice PRs merged elsewhere. Today this only happens when the review is loaded,
      the PR list is refreshed or our `git fetch --prune` deletes the source branch
- [ ] search people outside of the project's teams (Identities/Graph API)
- [ ] use a single database: `code-review-azdo-db.el` uses the built-in SQLite, and
      `code-review-db.el` uses closql

## Azure DevOps

- [ ] keep the preview API versions in one place, they are repeated at each call
- [ ] use `projectile-project-search-path` in `code-review-azdo-list-prs`
