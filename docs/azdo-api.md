# Azure DevOps API usage

What the backend asks from the
[REST API](https://learn.microsoft.com/rest/api/azure/devops/?view=azure-devops-rest-7.1).
Authentication, requests and paging are documented in
[azdo-core](https://github.com/lattarov/azdo-core).

## Endpoints

`PR` stands for `{project}/_apis/git/repositories/{repo}/pullRequests/{id}`.

| Method | Path                                                   | Purpose                                             |
|--------|--------------------------------------------------------|-----------------------------------------------------|
| GET    | `_apis/connectionData`                                 | Signed-in user                                      |
| GET    | `_apis/projects/{project}/teams`                       | Teams, for mentions and reviewers                   |
| GET    | `_apis/projects/{project}/teams/{team}/members`        | Team members, for mentions and reviewers            |
| GET    | `{project}/_apis/git/policy/configurations`            | Merge types a branch allows, and if it is protected |
| GET    | `{project}/_apis/policy/evaluations`                   | Policies a PR is waiting on                         |
| GET    | `{project}/_apis/git/repositories/{repo}`              | Repository id and default branch                    |
| GET    | `{project}/_apis/git/repositories/{repo}/pullrequests` | Active PRs                                          |
| POST   | `{project}/_apis/git/repositories/{repo}/pullrequests` | Create a PR                                         |
| GET    | `PR`                                                   | PR details                                          |
| PATCH  | `PR`                                                   | Title, description, draft, complete, auto-complete  |
| GET    | `PR/threads`                                           | Comments                                            |
| POST   | `PR/threads`                                           | New comment or feedback                             |
| PATCH  | `PR/threads/{thread}`                                  | Thread status                                       |
| POST   | `PR/threads/{thread}/comments`                         | Reply                                               |
| PATCH  | `PR/threads/{thread}/comments/{comment}`               | Edit a comment                                      |
| GET    | `PR/iterations`                                        | Last update, and the iteration of new threads       |
| GET    | `PR/commits`                                           | Commits                                             |
| GET    | `PR/statuses`                                          | External checks                                     |
| PUT    | `PR/reviewers/{id}`                                    | Vote, or add a reviewer                             |

Only PRs, teams and team members are paged. Commits stop at 500, and threads,
iterations, statuses and policy configurations at the server default.

The calls use `azdo-core-api-version`, except:

- Policy evaluations: `7.1-preview.1`, the endpoint only exists as a preview
- Teams: `7.1-preview.3`, the server refuses the documented `7.1`
- `connectionData`: no version, the endpoint is not documented

Previews are deactivated about 12 weeks after the matching release (see
[versioning](https://learn.microsoft.com/azure/devops/integrate/concepts/rest-api-versioning)).

## Quirks

Items marked with (*) were observed and are not in the official documentation.

### Votes and reviewers

- Drafts cannot be voted on (*). A review with a vote is refused before anything
  is sent, a review with only comments goes through.
- Reviewers are added without the `vote` field, and people already in the PR are
  skipped, to not reset their votes.

### Completing

- Auto-complete on a PR without required policies merges it at once (*).
- Auto-complete is canceled by setting `autoCompleteSetBy.id` to the empty GUID (*).
- `rebase` and `rebaseMerge` are not offered when the source branch has policies,
  as Azure DevOps does not rewrite a protected branch (*).

### Policies

- `policy/configurations` returns everything that applies to a branch, and
  `policy/evaluations` only what applies to a PR.
- Configurations without a `refName` in their scope are repository settings, e.g.
  file size, and do not make a branch protected.
- "Limit merge types" is the policy type `fa4e907d-c16b-4a4c-9dfa-4916e5d171ab`.
  Old configurations only have `useSquashMerge`: true allows only squash, false
  only a merge commit. When several policies apply, all of them must allow the
  merge type.

### Text

- Descriptions are limited to 4000 characters (*).
- `@<GUID>` is the mention that notifies the person (*).
