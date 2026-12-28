# Development Workflows

## Fork your own MPAS repository

For the purposes of this guide, let's assume that you are a user wanting to contribute a new feature, bug fix, GPU port or other optimizations to MPAS. Firstly, we recommend making a fork of the MPAS repository under your own github account. More instructions on how to fork the repository is available here https://docs.github.com/en/pull-requests/how-tos/work-with-forks/fork-a-repo


Following the fork, you can clone your own fork of MPAS. You will most likely need to pull just the develop branch to start work on
```bash
git clone -b develop git@github.com:my_username/MPAS-Model.git my_mpas_work
```

## Branches

Work happens on a topic branch off `develop`:

```bash
git checkout develop
git pull upstream develop
git checkout -b feature/short-descriptive-name
```

Use prefixes (`feature/`, `bugfix/`, `optimize/`, `gpu/`) so the purpose is
obvious from `git branch -a`.


## Development environments

### VSCode









## Opening a Pull Request in the MPAS-A repository

Before you open a PR, check the following:

1. Scope and branch
The PR has one purpose and is small enough to review; a large changeset that touches a lot of files/directories in MPAS takes much more effort to review. The work is on an <area>/<topic> branch in your fork of MPAS, rebased on the current develop (or on an active hotfix branch, for a patch-release bug fix). If the change needs edits to externally maintained code, those were made upstream first.
2. Code
In general, the new code follows the formatting of the file it is in and the MPAS-A good practices (https://contributors-mpas-a.readthedocs.io/en/latest/contributing/things-not-to-do/), and existing code outside the PR's topic has no changes. Debug prints, commented-out code and unused variables that you added while developing are removed, and the comments you added are brief and useful to other developers and reviewers.
3. Commits
The history is one or a few commits, each with a clear purpose, and no TEMPORARY: or fix-up commits are left. Each commit message has a summary on the first line of 80 characters or fewer, followed by a blank line, and then the body wrapped at 80 characters. See the following section on how to clean up the commit history
4. Testing
The testing comment says whether results are bit-for-bit with develop, and if not, why they differ and by how much. It lists the cases, compilers and precisions that were run, and reports CPU performance before and after the change, and GPU performance if available. see [Testing](testing.md) for more details.
5. AI usage
The description is plain prose wrapped at 80 characters that says why the change is needed, what it does and the effect for users, and lists related PRs and any AI use. The contributor, not an agent, has confirmed the repo, base branch and head branch for gh pr create --repo MPAS-Dev/MPAS-Model --base <branch>, and makes the contributor statement: "This contribution is submitted by a real person. If AI tools or agents were used in its preparation, I have personally reviewed and take responsibility for all submitted content, code and proposed changes."
6. Update relevant documention  
    The User's Guide is updated if you changed namelist options, stream defaults, or build flags


### PR target

When 

### Description template

```markdown
## Summary
What this PR changes, in 2–3 sentences.

## Type
- [ ] Bug fix · [ ] Feature · [ ] Performance · [ ] Docs · [ ] Refactor

## Testing
- [ ] Tests you ran, and how you know the change is correct
- [ ] Performance numbers attached (if optimization)

## Related issues
Closes #NNN
```

If you add namelist or output changes, list the new group/option names
and their defaults; downstream users search for exactly these.


# Commit history and messages

It is normal during the process of development to regularly checkpoint our 
code changes in the form of commits. It is also expected that many such
commits may not have the most descriptive commit messages. However,
before opening up a Pull Request on the MPAS-Dev/MPAS repository, we
ask that the commit history is cleaned up into a few small commits with a
descriptive commit message for each one.

In community models, such as MPAS, a descriptive commit message can
help understand code changes long after the PR discussion is forgotten.
And a cleaned up commit history speeds up the review process.


## Reworking commit history with git interactive rebase

Suppose we have a certain changeset to MPAS that is ready to submitted as a
Pull request to the main repository. This work was built off of the develop branch
and contains about 10-20 commits. We can begin by cleaning up the commit
history, so that our Pull Request tells a more coherent story to the developers
who will be reviewing this PR. The git interactive rebase tool can be very helpful
for this task.


```bash
git checkout develop
git pull upstream develop
git checkout -b feature/short-descriptive-name
```


The first ~80 characters show up in `git log --oneline`, so make them
searchable: module or routine names, the compiler and version when
relevant, and the kind of change.

Start the subject line with a phrase that says what kind of change it is:
`Fix` for a bug fix, `Optimize` for a performance or memory improvement,
`feature:` for new functionality, or another label that fits. Readers can
then tell what a commit does at a glance, and `git log --oneline` is easy
to scan.

The body should answer:

- What was the original problem or requirement?
- What did you do? Is this an optimization, a new feature or a bug fix?
- What's the measurable impact, based on your testing? (memory saved, speedup, test that now passes)

## Example

```
Only perform terrain blending on domain boundary if config_vertical_grid is set

Previously, the init_atmosphere core would attempt to blend terrain on the
boundary of limited-area domains for any of the main stages of processing in the
real-data initialization case (config_init_case == 7): config_static_interp,
config_vertical_grid, or config_met_interp.

Blending terrain along the domain boundary generally only makes sense when
generating a vertical grid, which depends on the terrain field. If only
interpolating meteorological fields, the vertical grid is taken from the input
file, and so blending boundary terrain has no effect. And, while it is in
principle possible to blend the boundary terrain immediately after interpolating
static fields, this would lead to a terrain field that was tied in some sense to
a particular first-guess dataset (e.g., ERA5).

This commit modifies the logic surrounding the blending of boundary terrain, so
that the blend_bdy_terrain() routine is only called if both
config_blend_bdy_terrain and config_vertical_grid are set in the namelist.
```

## A few more tips

- Give every commit a message that describes it; "Fix bug" leaves the
  reader guessing which bug.
- Keep unrelated changes in separate commits, so each one can be
  reviewed, reverted or cherry-picked on its own.
- Leave authorship to git rather than adding comments like
  `! Modified by ABC on …` in the code.





## New features

Identify which cores, modules, and Registry entries you'll touch before
writing code. Mirror existing patterns: new physics schemes follow the
existing ones in `core_atmosphere/physics/`; new diagnostics live under
`diagnostics/`.

Default namelist values should preserve current behavior. If you add a
field to the default `output` stream, explain in the PR why it belongs
there, since it makes every user's history files larger.

User-facing changes need an update to the
[User's Guide](https://www2.mmm.ucar.edu/projects/mpas/site/documentation/users_guide.html);
internal interfaces use [FORD](standards.md#ford-documentation). Tests are
covered in [Testing](testing.md).

## Bug fixes

If the bug is compiler-specific, note the compiler and version in the
commit message, along with how you found it. The smallest change that
fixes the bug, in a stand-alone PR, is the easiest to review and to
backport.

## Optimization

Profile first. Establish a baseline (runtime, memory, scaling on a
representative case), optimize one axis at a time, and measure after each
change. Check correctness with a bit-for-bit comparison or ECT; see
[Testing](testing.md).

## GPU acceleration (OpenACC)

The dycore is fully ported to OpenACC. v8.4.0 added two patterns worth
following in new GPU code:

- **Batched data movement.** Most fields transfer once at the start and end
  of a dynamics step rather than per routine.
- **GPU-aware MPI halo exchanges.** Set `config_gpu_aware_mpi = .true.` in
  `&development` when linked against a GPU-aware MPI to skip host staging.

Use explicit `enter data`/`exit data` regions at routine boundaries with
`present(...)` clauses on parallel loops:

```fortran
!$acc parallel loop collapse(2) present(field, mesh)
do iCell = 1, nCells
    do k = 1, nVertLevels
        ! computation
    end do
end do
!$acc end parallel loop
```

Build with `OPENACC=true`. Validate against the CPU output.
