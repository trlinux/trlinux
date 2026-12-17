# TR Log for Linux — instructions for Claude and other assistants

The Linux port of TR Log, the contest logging program by Larry "Tree" Tyree, N6TR.
Written in Free Pascal with some C. Maintained by Tree (N6TR), George Fremin (K5TR)
and Trey Garlough (N5KO). These are the rules the three of us agreed on in
December 2026. Follow them no matter who is running Claude.

## Layout

| Folder | What it is |
|---|---|
| `src/` | Source for `trlog` (the logger) and `post` (the post-contest program) |
| `log/` | Where the built programs are installed, with the runtime data (`*.DOM`, `CTY.DAT`) |
| `doc/` | The manual, in LaTeX |
| `files/` | Extra files shipped with a release |
| `RELEASE_NOTES` | What changed, newest first. Add to it in the same commit as the change. |

## Building

- Needs `fpc`, `gcc` and the libraries listed in `readme.md`. It builds on Linux only.
- Programs only: `cd src && make && make install && make -f Makefile.post`
- Everything, with the manual (needs LaTeX): `make` in the top folder.
- After changing source, rebuild before testing, and check that `log/trlog` is newer
  than the source.

## Branches and merging

- `master` is the main branch. Everything ends up there.
- Keep branches short: a few days, one fix or feature each, then merge.
  Small fixes can go straight to `master`.
- Before merging a branch: bring `master` into it, rebuild and test. Then merge.
- Do not start long-lived branches. The longer a branch lives, the further it drifts.

## Version numbers

Nobody edits a version number.

- A release is a git tag, for example `v0.63`.
- `make` asks git for the version and writes `src/versions.inc` (see `src/mkversion.sh`).
  That file is not in git. Do not commit it.
- A build made at the tag says `Linux 0.63`. A build made 14 commits later says
  `Linux 0.63-14-g1783ae0`: the last release, the changes since it, and the commit.
  `-dirty` on the end means it was built with changes that were not committed.
- When someone reports a problem, ask for the version first. It tells you which code
  they ran.

## Review

Review by another person is not required.

- Before merging, run `/code-review` on the change and fix what it finds.
- For a change to the core, open a pull request and give the others a day to look
  before merging. The core is: logging QSOs, dupe checking, serial numbers, and
  writing the log file.
- Everything else: merge it yourself once you have built and tested it.
- If something breaks, the commit history shows what changed, and any commit can be
  undone with `git revert`.

## Releases

- Do a release before a major contest, or after a batch of fixes people want.
- Steps: update `RELEASE_NOTES`, tag the commit on `master` (`v0.63`), and create the
  GitHub release from that tag. The workflow in `.github/workflows/release.yml` builds
  the package and attaches it. It stops if the build's version does not match the tag.
- Between releases, anyone who wants the latest can pull `master` and run `make`.

## Contest safety

- Do not merge anything risky to `master` in the week before a big contest.
- During a contest, run a tagged release, and keep the previous release next to it.

## Gotchas

- Some source files are not plain ASCII (for example `src/postcab.pas`,
  `src/logcontact.pas`). Search with `LC_ALL=C grep`, or matches can be missed.
- There are no automated tests. Testing means building and running the program.
