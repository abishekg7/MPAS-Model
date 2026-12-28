# Contributor's Guide

This guide is intended for developers working on various aspects of the MPAS Atmosphere model, such as adding physics,
modifying the dycore, optimizing modules, or extending the model and wanting to contribute the model to the community.

If you're trying to *build and run* an existing release, the
[MPAS-A User's Guide](https://www2.mmm.ucar.edu/projects/mpas/site/documentation/users_guide.html)
is a better starting point.


## Talk to us

Before opening up a pull request that implements a substantial changeset, talk to us. Issues can be one way of communicating with developers and rest of community




## Guidelines

The following are some pre-requisites for community contributions (Pull Requests) to be merged into the MPAS repository.

- Scope and branch
The Pull Request has one purpose and the changes introduced in the PR needs to be minimal; a large changeset that touches a lot of files/directories in MPAS takes much more effort to review. The work is on an <area>/<topic> branch in your fork of MPAS, rebased on the current develop (or on an active hotfix branch, for a patch-release bug fix). If the change needs edits to externally maintained code, those were made upstream first.
2. Code
In general, new code and modifications to existing code follow the formatting of the file and directory (if new file) it is in and the MPAS-A good practices (https://contributors-mpas-a.readthedocs.io/en/latest/contributing/things-not-to-do/). Debug prints, commented-out code and unused variables introduced while developing are removed, and the comments you added are brief and useful to other developers and reviewers.
3. Testing
Before submitting a PR for review, the developers have performed a suite of tests appropriate to the scope of changes introduced in the PR. A comment describing the kind of tests performed, listing the compilers, build options, cases run, whether results are bit-for-bit with develop, and if not, why they differ and by how much. See [Testing](testing.md) for more details.
4. Commit history
MPAS developers do not squash and merge PRs, which flattens commit history, and we rely on descriptive commit messages and history to self document the code. Prior to the final PR approval, the commit history contains one or few commits, each with a commit message clearly describing the changes introduced, and no temporary or fix-up commits are left. Each commit message has a summary on the first line of 80 characters or fewer, followed by a blank line, and then the body wrapped at 80 characters.
5. PR description and declaration of AI usage
The PR description is plain prose wrapped at 80 characters that says why the change is needed, what it does and the effect for users, and lists related PRs and explaining any AI use. The contributor confirms that they have submitted the PR themselves, and not an AI agent, and makes the contributor statement: "This contribution is submitted by a real person. If AI tools or agents were used in its preparation, I have personally reviewed and take responsibility for all submitted content, code and proposed changes."
6. Update relevant documention  
    The User's Guide is updated if you changed namelist options, stream defaults, or build flags



## MPAS branches


MPAS uses the [Gitflow](https://www.atlassian.com/git/tutorials/comparing-workflows/gitflow-workflow) git branching model. On a day to day basis, most work on MPAS is contributed to the develop branch, whereas the `master` branch holds the MPAS release history. 

To contribute a feature, create a feature branch from develop...


