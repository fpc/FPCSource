# gitlab

Client for the GitLab REST API v4 and for GitLab work items over GraphQL.

## Units

| Unit | Namespaced | Contents |
|---|---|---|
| `gitlabclient` | `Api.Gitlab.Client` | `TGitLabClient`: REST requests with retries, rate limit, pagination and typed helpers |
| `gitlabgraphql` | `Api.Gitlab.GraphQL` | `TGitLabGraphQL`: queries, cursor pagination, global ids |
| `gitlabworkitems` | `Api.Gitlab.WorkItems` | `TGitLabWorkItems`: issues, tasks and epics as REST-shaped JSON, status/label/assignee updates |

## Configuration

`TGitlabConfig` holds the REST root (`BaseURL`, default `https://gitlab.com/api/v4/`), the token
(`APIKey`, sent as `Authorization: Bearer`), a `ProjectID` and an optional `GraphQLURL`. Without
`GraphQLURL` the GraphQL endpoint is `BaseURL` with `api/v4/` replaced by `api/graphql`.
`LoadFromFile` and `LoadFromIni` read the same names from a `[Gitlab]` section.

## Requests

`TGitLabClient.Create(aConfig)` sends its requests through a new `TFPHTTPWebClient`.
`Create(aConfig, aWebClient, aOwnsWebClient)` takes any `TAbstractWebClient`, for instance one with
`KeepConnection`, timeouts and `VerifySSLCertificate` set, or a scripted client in tests.

Every request goes through `Execute`:

- transport failures, 5xx answers, 429 and 503 are retried `RetryPolicy.MaxRetries` times;
- the delay is `BackoffBase * 4^attempt` seconds, at most `MaxBackoff`, with ±25 % jitter;
  429 and 503 wait for `Retry-After` (seconds or an HTTP date) instead;
- `RetryPolicy.MinInterval` spaces consecutive requests;
- a non-2xx answer raises `EGitLabHttpError` (`StatusCode`, `URL`, `Body`), a transport failure
  on the last attempt raises `EGitLabTransportError`;
- `Abort` interrupts a retry or rate-limit wait with `EGitLabAborted`.

`OnLogMessage` receives log lines with a level, `OnLog` the same lines as text, and
`OnRequestDone` the verb, URL, status (0 without an answer) and duration of each attempt.

A client, its web client and its rate-limit state belong to one thread at a time; only `Abort`
may be called from another thread.

## Lists

`GetAllResources` and `ForEachResource` ask `per_page=PageSize&page=N` and follow `x-next-page`,
then `x-total-pages`, and stop on an empty page or a page shorter than `PageSize`. The
`ForEachResource` callback ends the enumeration by setting its `var aContinue` to `False`.

Typed helpers: `GetCurrentUser`, `GetGroups`, `GetGroup`, `GetProject` (ids or full paths),
`GetGroupLabels`, `GetProjectLabels`, `GetGroupMilestones`, `GetProjectMilestones`,
`GetGroupIterations`, `GetProjectIterations` (empty on 404) and `DownloadUpload` (GitLab 17.4 or later).

## Work items

```pascal
lClient:=TGitLabClient.Create(lConfig);
lItems:=TGitLabWorkItems.Create(lClient);
lList:=lItems.FetchWorkItems(wisGroup,'my/group',IncDay(LocalTimeToUniversal(Now),-7));
```

`FetchWorkItems` returns the issues and tasks of a group (with subgroups) or a project, last
updated first, each flattened by `FlattenWorkItem` to the REST issue shape (`id`, `iid`, `state`
`opened`/`closed`, `labels`, `assignees`, `author`, `milestone`, `iteration`, `work_item_status`,
`epic_id`, ...). `FetchEpics`, `FetchWorkItemIds`, `FetchAssigneeIds` and `UpdateWorkItem`
(status, labels, assignees) complete it. GraphQL `errors` raise `EGitLabGraphQLError`.

## Examples and tests

- `examples/closetodo`: closes to-do items of closed issues.
- `examples/issuestats`: issue and merge request statistics of a project.
- `examples/workitems`: lists the work items of a group or project, or sets the status of one.
- `tests/testgitlab.lpr`: fpcunit suite against the scripted web client in `tests/scriptedwebclient.pas`.
