# Contributing to Issie


* See the Issie `Info --> Bug Reports` for information about how to report a possible bug in an Issie issue
* There is an automatic test suite: `npm run test` runs 905 tests in about a hundred seconds. Run it before you make a PR, and add to it — see [Tests/README.md](Tests/README.md), which also says how to run a single group in seconds
* CI runs that suite on every push and a failure blocks. It does **not** run the `Issie.VerilogCompiler` group (skipped whenever `CI` is set) or `npm run typecheck`, so run those locally when your change touches what they cover. In your PR, say how much you have tested the change, or why you think it won't break anything
* If you are writing new code take to heart the extensive [Issie coding guidelines](https://github.com/tomcl/issie/wiki/1---Coding-guidelines-for-ISSIE)

## Working on Issie from a fork

Several people work on Issie at once, on features that rarely overlap, but a bug fix to shared code
can change behaviour anyone's work depends on. Keep up with master so that you find out early.

### Set up once

```bash
git clone https://github.com/<you>/issie.git
cd issie
git remote add upstream https://github.com/tomcl/issie.git
git switch -c my-feature          # work on a branch, never on your fork's master
```

Your fork's `master` then stays a plain copy of upstream's, and updating it never conflicts.

### Update often - at least weekly, and whenever a fix you care about lands

```bash
git fetch upstream
git rebase upstream/master        # or: git merge upstream/master
git push --force-with-lease       # needed after a rebase; your branch, nobody else's
```

Either rebase or merge is fine. PRs are squash-merged, so master gets one commit per PR whichever
you use. A merge resolves each conflict once and needs no force-push; a rebase replays your commits
one at a time and may ask you to resolve the same conflict more than once (`git config rerere.enabled
true` remembers resolutions). Never force-push a branch someone else is also working on.

**After every update, run the tests, not just the build**: `CI=true npm run test` (about 80s). An
update that applies with no conflicts can still be wrong - a fix on master may have changed
behaviour your code relied on, and only running it shows that.

### Before you open or merge a PR

Update once more, run the tests again, and push. A PR is merged only when it is up to date with
master and CI passes.

### Where clashes happen even when features don't overlap

These files are touched by almost every change, so expect conflicts there and resolve them by keeping
both sides:

- `src/Renderer/Model/ModelType.fs` - the `Msg` union. Most features add a message, and each one
  also needs its entry in `UpdateHelpers.fs`.
- `src/Renderer/UI/Update.fs` - the message handlers.
- The compile lists in the `.fsproj` files, and the list of test groups in
  `Tests/Issie.Tests/Main.fs`. These conflicts look trivial, but a line dropped while resolving one
  still compiles and silently loses a file or a group of tests. Check the test count after resolving.
- `package-lock.json` - do not merge it by hand. Take master's version with
  `git checkout upstream/master -- package-lock.json`, then run `npm install` and commit the result.
- The test counts quoted in `README.md`, `CLAUDE.md`, `AGENTS.md`, `CONTRIBUTING.md` and
  `Tests/README.md`. Leave them alone; they are refreshed at release time.

### Found a bug in shared code?

Fix it in its own small PR, branched from `upstream/master`, rather than inside your feature. It then
reaches everyone else at their next update instead of when your feature merges, and your feature PR
stays about your feature.
