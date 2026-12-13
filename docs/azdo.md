# Azure DevOps

The backend uses [azdo-core](https://github.com/lattarov/azdo-core) for
authentication and requests. It is not on MELPA yet, so install it from its
repository. With Doom Emacs:

``` emacs-lisp
(package! azdo-core :recipe (:host github :repo "lattarov/azdo-core"))
```

## Auth

By default the Azure CLI provides the token: install `az` and run `az login`.

To use a personal access token instead:

1. Create a token scoped to your organization
2. Set `azdo-core-auth-method`

``` emacs-lisp
(setq azdo-core-auth-method 'auth-source-pat)
```

Add a line to your auth source file, usually `~/.authinfo.gpg`, with your
organization and token:

```
machine dev.azure.com login YOURORGANIZATION password YOURTOKENGOESHERE
```

## Local clone

Azure DevOps does not provide the diff of a PR, so it is computed in a local
clone of the repository. If you are not inside the clone you will be prompted for
it once. You can also set it beforehand:

``` emacs-lisp
(setq code-review-azdo-repository-directories
      '(("org/project/repo" . "~/dev/repo")))
```

## Commands

Besides `code-review-start`, inside a clone you can use:

- `code-review-azdo-list-prs` to pick one of the active PRs
- `code-review-azdo-current-branch` to review the PR of the current branch
- `code-review-azdo-new-pr` to open a PR

More options with `M-x customize-group`, entering `code-review-azdo` at the prompt.

See [API usage](./azdo-api.md) for the endpoints behind each feature.
