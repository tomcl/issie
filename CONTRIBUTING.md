# Contributing to Issie


* See the Issie `Info --> Bug Reports` for information about how to report a possible bug in an Issie issue
* There is an automatic test suite: `npm run test` runs 905 tests in about a hundred seconds. Run it before you make a PR, and add to it — see [Tests/README.md](Tests/README.md), which also says how to run a single group in seconds
* CI runs that suite on every push and on every pull request, and a pull request cannot be merged until it passes. It does **not** run the `Issie.VerilogCompiler` group (skipped whenever `CI` is set) or `npm run typecheck`, so run those locally when your change touches what they cover. In your PR, say how much you have tested the change, or why you think it won't break anything
* If you are writing new code take to heart the extensive [Issie coding guidelines](https://github.com/tomcl/issie/wiki/1---Coding-guidelines-for-ISSIE)

## Working on Issie: a step-by-step guide

Several people work on Issie at once. Your features may never overlap, but a bug fix to shared code
can change behaviour that your work depends on. The way to stay safe is to bring the latest
`master` into your work often, so that any clash shows up early while it is small.

You work in your own copy of Issie on GitHub (a **fork**), and send your work back as a **pull
request** (a PR). Nobody can change `master` directly: every change arrives as a PR, and a PR can
only be merged once the tests pass on it and it is up to date with `master`.

You need [git](https://git-scm.com/downloads), a GitHub account, and a working Issie build - see
the [README](README.md). Every command below is typed in a terminal, in your `issie` folder.

### 1. Make your fork and clone it (once)

1. Sign in to GitHub, open <https://github.com/tomcl/issie> and click **Fork** (top right), then
   **Create fork**. You now have `https://github.com/YOUR-NAME/issie`.
2. Clone **your fork**, not the original, and tell git where the original is. Git calls the
   original `upstream`; your fork is `origin`.

   ```bash
   git clone https://github.com/YOUR-NAME/issie.git
   cd issie
   git remote add upstream https://github.com/tomcl/issie.git
   git remote -v                     # should list origin (your fork) and upstream (tomcl)
   ```

### 2. Start a branch for your work

Never work on `master`, even in your fork. Make a branch with a name that says what it is for:

```bash
git fetch upstream
git switch -c my-feature upstream/master
```

`git branch` shows which branch you are on; the current one has a `*`.

### 3. Commit as you go

Commit whenever something works, even partly. Small commits are easier to update later.

```bash
git status                        # what has changed
git add -A                        # stage all of it (or name files)
git commit -m "Say what this change does"
git push -u origin my-feature     # the first time; after that just: git push
```

Pushing to your fork backs your work up, and runs the tests on it there (see the **Actions** tab of
your fork).

### 4. Bring in the latest master - at least weekly, and always before a PR

This takes your commits off, moves your branch to the end of the latest `master`, and puts your
commits back on top, one at a time. That is a **rebase**.

```bash
git status                        # must say "nothing to commit" - commit first if not
git fetch upstream
git rebase upstream/master
```

**If it finishes with no message about conflicts**, go straight to *Check and push* below.

**If it stops with `CONFLICT`**, git could not combine one of your commits with a change on
`master` by itself, and needs you to decide. Nothing is lost. It tells you which files; so does
`git status` (under "both modified"). Open each one and find the marked blocks:

```text
<<<<<<< HEAD
what master has here now
=======
what your commit wants here
>>>>>>> 1a2b3c4 (Your commit message)
```

During a rebase the **top half is master's** and the **bottom half is yours** - the opposite of
what most people guess. Edit the block into what the code should be: usually both changes, combined.
Delete all three marker lines. Then:

```bash
git add path/to/the/file          # for each file you fixed: this marks it resolved
git rebase --continue             # carries on with your next commit; may stop again
```

Repeat until git says it has finished. If you get lost at any point, this puts everything back
exactly as it was before you started, and you can ask for help:

```bash
git rebase --abort
```

Because a rebase replays your commits one at a time, the same conflict can come back for a later
commit. `git config --global rerere.enabled true` (once) makes git remember how you resolved it.

**Check and push.** An update can apply with no conflicts and still break your code - a fix on
`master` may have changed something your code relied on. So build and run the tests:

```bash
npm run typecheck
CI=true npm run test              # bash / Git Bash, macOS, Linux: about 80 seconds
$env:CI="true"; npm run test      # the same in Windows PowerShell
```

Then push. After a rebase an ordinary `git push` is refused, because your branch's history has been
rewritten; this is expected, and safe on a branch that only you use:

```bash
git push --force-with-lease
```

`--force-with-lease` refuses if your fork has commits you have not got, so it cannot overwrite work
you did not see. Never force-push a branch that someone else also pushes to.

**Merge instead of rebase.** If rebasing is giving you trouble, `git merge upstream/master` does
the same job: you resolve each conflict only once (the markers are then `HEAD` = yours, the other
side = master's), and a plain `git push` works afterwards. PRs are squashed into a single commit
when they are merged, so `master` ends up the same either way.

### 5. Open a pull request

1. Update and test as in step 4, and push.
2. On GitHub, open your fork. It offers **Compare & pull request** for a recently pushed branch;
   otherwise open the **Pull requests** tab, click **New pull request**, and choose
   `tomcl/issie` `master` on the left and your fork's branch on the right.
3. Give it a title that says what it does - this becomes the commit message on `master` - and in the
   description say what it changes, how you tested it, and which issue it fixes (`Fixes #123`). Add
   a screenshot or GIF for anything visible.
4. Leave **Allow edits by maintainers** ticked.

### 6. While the PR is open

- **Checks.** The tests run on the PR itself, and the PR cannot be merged until `test-suite` has
  passed. The first time you open a PR, a maintainer may have to click to let the checks run at all.
  If a check fails, click **Details** to see which test, fix it on your branch, and push: the PR
  updates itself, and the checks run again.
- **"This branch is out of date with the base branch".** `master` has moved on since you last
  updated. Do step 4 again and push. (GitHub's **Update branch** button also works, but it adds a
  commit to your branch on GitHub, so run `git pull` before you do anything more locally.)
- **Review comments.** Make the changes on the same branch and push. Do not open a new PR.

### Files where you can expect conflicts

These are touched by almost every change, so conflicts appear here even when your work has nothing to
do with anyone else's. The answer is nearly always to keep both sides:

- `src/Renderer/Model/ModelType.fs` - the `Msg` type. Most features add a message, and each one also
  needs its entry in `UpdateHelpers.fs`.
- `src/Renderer/UI/Update.fs` - the message handlers.
- The file lists in the `.fsproj` files, and the list of test groups in `Tests/Issie.Tests/Main.fs`.
  These look trivial, but a line dropped while resolving one still compiles and silently leaves out a
  file or a group of tests. Check the number of tests after resolving.
- `package-lock.json` - do not edit it by hand. Take master's copy, regenerate it, and add it:

  ```bash
  git checkout upstream/master -- package-lock.json
  npm install
  git add package-lock.json
  ```

- The test counts quoted in `README.md`, `CLAUDE.md`, `AGENTS.md`, this file and `Tests/README.md`.
  Leave them alone; they are refreshed at each release.

### Found a bug in shared code?

Fix it in a separate small PR rather than inside your feature: it then reaches everyone else at their
next update, instead of whenever your feature is merged. Commit or stash your feature work first, then:

```bash
git fetch upstream
git switch -c fix-the-bug upstream/master
# fix, commit, push, open a PR as in steps 3-5
git switch my-feature             # back to your feature afterwards
```

Once the fix is merged, your next update (step 4) brings it into your feature branch.

### If you have write access to tomcl/issie

You can skip the fork: clone `https://github.com/tomcl/issie.git` and push your branch there
(`origin` is then the original, so use `origin` wherever this guide says `upstream`). Everything else
is the same - `master` still only changes through a PR. Only maintainers can create release tags
(`v1.2.3`); pushing one is refused.
