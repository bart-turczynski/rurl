# Archive anchors

The local mirror this file used to describe (`~/Projects/_backups/rurl.git`,
the `backup` remote) was retired on 2026-12-23 on the owner's ruling: where the
local clone and GitLab are aligned, no extra local backup is kept. Do not create
another mirror or bundle as a routine backup. Branch tips that lived only on the
mirror, and its pre-migration GitHub snapshot, were dropped with it. The file
keeps its name because records link to it.

## Archive anchors live under `refs/archive/`, not `refs/tags/`

A tag on `origin` is public: GitLab's tag page and r-universe (which lists
every tag next to the real releases) show it, and the GitHub push mirror has
carried tags too, even though it is configured for protected branches only. So
since 2026-10-08 (RURL-bgsonqdo) `refs/tags/` holds **release tags only**
(`vX.Y.Z`, plus `v1`, the 1.0.0 release tag that `NEWS.md` links to), and every
internal anchor is a ref under `refs/archive/<name>`, keeping the name it had as
a tag:

| Anchor | Object | Cited by |
|---|---|---|
| `v3/cp-snapshot-1`, `-2`, `-3` | annotated tags `a0280a1`, `acd4a47`, `0c81a4f` | `work/url-v3/` records and `registers/snapshots.log` |
| `v3-control-plane-final`, `v3-control-plane-final-main` | annotated tags `adb931a`, `78c2a4e` | [ADR 0014](adr/0014-retire-the-v3-control-plane.md) |
| `abandoned/seal-p0.6-g3-acceptance-3`, `abandoned/seal-p0.11`, `abandoned/gitlab-ci-probe` | commits `584d800`, `904afa7`, `594bc46` | this file |

Each anchor is the same object its tag was, annotated tag objects included.
`abandoned/seal-p0.11` (1 commit) and `abandoned/gitlab-ci-probe` (3 commits)
reach commits no branch holds, so these refs are what keeps them on `origin`.
The records under `work/url-v3/` that name these anchors (the `decisions/`
frontmatter, contracts, registers) are frozen history and still say "tag"; they
are not edited. Read every such name as `refs/archive/<name>`.

A clone does not fetch `refs/archive/*` by default. To get them:

```sh
git fetch origin 'refs/archive/*:refs/archive/*'
# or every fetch:
git config --add remote.origin.fetch '+refs/archive/*:refs/archive/*'
```

**New anchors go under `refs/archive/`, never `refs/tags/`:**
`git update-ref refs/archive/<name> <commit>` and
`git push origin 'refs/archive/<name>'`. That push goes to a remote, so the
pre-push hook runs fleet-ci's gate for it, as for any push to `origin`; an
anchor at a commit from before the fleet-ci migration has no `.fleet-ci.yml`,
and the gate refuses it, so only the owner pushes one, with `--no-verify`.
A push cannot delete a tag protected by the `v*` rule (GitLab: "You can only
delete protected tags using the web interface"), and one such ref makes GitLab
reject every ref in that push, so a wrong tag costs more to remove than to
never create.
