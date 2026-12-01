# Shared Git hooks

`prepare-commit-msg` adds Agency identity trailers to commits. `post-rewrite`
warns after an amend or rebase rewrites a commit already reachable from its
upstream (falling back to local `origin/*` refs). Both hooks are advisory and
must leave Git operations able to complete.

They are installed as absolute symlinks so the maintained copies here apply
uniformly:

```sh
ln -s /home/joe/code/futon3c/scripts/git-hooks/prepare-commit-msg .git/hooks/
ln -s /home/joe/code/futon3c/scripts/git-hooks/post-rewrite .git/hooks/
```

As of 2026-12-01, both hooks are linked only into `futon3c`, `futon0`, and
`futon2`. Check for an existing hook before linking; never overwrite one.
