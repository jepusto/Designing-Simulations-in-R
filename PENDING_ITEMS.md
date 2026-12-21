# Pending tasks to do

## Shrink the repo by rewriting git history

*Written 2026-12-21. Do this once things are settled: PR #66 merged, no other open branches or PRs, and James on board.*

### Why

A fresh clone downloads about 530 MB, but the current files are only about 100 MB. The rest is git history: build output that was committed at some point and later deleted, plus old versions of the big simulation results files. Every clone still carries all of it.

Breakdown of main's history (compressed sizes):

| What | Size |
|---|---|
| `data/` and `results/`, all versions (the current versions are most of this) | ~143 MB |
| knitr cache folders (`*_cache/`), never needed | ~96 MB |
| old `docs/` site builds (43 versions of the PDF alone) | ~76 MB |
| figure folders (`*_files/`) | ~11 MB |
| top-level PDF/EPUB/TeX/HTML builds | ~10 MB |
| `_book/` build output | ~2 MB |

About 195 MB of that is build output that should never have been committed, and perhaps another 45 MB is old versions of results files. Removing both should get a clone down to roughly 150 MB.

The `gh-pages` branch used to add another ~96 MB, because every deploy added a commit. As of 2026-12-21 the deploy workflow uses `single-commit: true`, so that history is dropped on the next deploy and this plan doesn't need to touch `gh-pages`.

### What it costs

Rewriting history changes every commit ID. That means:

- `main` has to be force-pushed, which needs branch protection relaxed for a moment if it's on.
- Everyone with a clone (James, Megha, any other machines, and the `.worktrees/` checkouts) has to re-clone, or their next push brings the old history straight back.
- Any open branches or PRs break and have to be recreated from the new history, which is why to wait until none are open.
- Old commit links in issues and PR comments stop pointing at the right thing.

### Steps

1. Agree with James on a day, and make sure everyone has pushed everything and stopped working.
2. Make a full backup first: `git clone --mirror https://github.com/jepusto/Designing-Simulations-in-R.git backup.git`.
3. Install `git-filter-repo` (`brew install git-filter-repo`) and work in a fresh mirror clone, not the Dropbox copy.
4. Strip the build output from all history:
   ```
   git filter-repo --invert-paths \
     --path-glob '*_cache/*' --path docs/ --path _book/ --path-glob '*_files/*' \
     --path Designing-Simulations-in-R.pdf --path Designing-Simulations-in-R.epub \
     --path Designing-Simulations-in-R.tex --path Designing-Monte-Carlo-Simulations-in-R.pdf \
     --path Designing-Monte-Carlo-Simulations-in-R.tex --path index.pdf
   ```
   Check the list against `git log --all --stat` first, since there may be other one-off build files.
5. Optionally drop old versions of the big results files too, keeping only the current ones. One way is `git filter-repo --strip-blobs-bigger-than 5M`, but that also removes current files, so add those back in a new commit afterwards. Decide whether this is worth the extra fiddliness.
6. Check the result: render the book from the rewritten repo, compare `git ls-files` with the old `main`, and confirm the size with `git count-objects -vH`.
7. Force-push `main` (and any other branches worth keeping), then tell everyone to re-clone. Delete stale branches on GitHub at the same time.
8. Ask GitHub Support to run garbage collection on the repo. Until they do, the old objects may still exist server-side, even though new clones won't download them.

### Also worth deciding at the same time

- Whether large simulation results belong in git at all. Alternatives are attaching them to a GitHub release, putting them on OSF, or using Git LFS, so the book downloads them only when it needs them. `results/simulation_CRT.rds` (19 MB) and `data/discipline_simulation.rds` (11 MB) are the biggest.
- Whether to add a pre-commit check or `.gitignore` rules that stop build output (`*.pdf`, `*.epub`, `*_cache/`) being committed again.
