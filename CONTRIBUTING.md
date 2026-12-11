Contributions should normally be made via a pull-request against the main
repository at https://github.com/alire-project/alire

For complex or controversial contributions, please open an issue first to
gather feedback and discuss the design before starting work that might be
ultimately not accepted.

The guidelines below apply to everyone working on the code, people and coding
agents alike. Agents should also read `/AGENTS.md`.

If you use AI tools when contributing, please also read `/AI_POLICY.md`.

# Project Overview

This project is a command-line tool (`alr`) and a supporting library
(`libalire`) designed to manage dependencies in Ada and SPARK projects, and
related operations like initialization, building, and running tests.

This tool fulfills a similar role as `cargo` for Rust, `go` for Go, `opam` for
OCaml, for the Ada language and its subset SPARK.

The tool leverages an online repository of packages (crates) which is a regular
git repository at GitHub, named the "community index".

## Folder Structure

- `/src/alire`: Contains the source code for the library.
- `/src/alr`: Contains the source code for the command-line tool.
- `/src/templates`: Contains generated source files from templates.
- `/deps`: Contains the dependencies as git submodules, used by `alr_env.gpr`.
  `/deps/_configs` contains configuration files for dependencies that do not
  commit their own.
- `/doc`: Contains documentation for the project, including index specification
  and user guides, used also for generating the website.
- `/doc/catalog-format-spec.md`: Contains the specification for the
  index format used by the project.
- `/doc/user-changes.md`: Contains notices about user-facing changes.
- `/testsuite`: Contains the test suite for the project, including unit tests
  and integration tests.
- `/testsuite/tests`: Contains end-to-end tests using the Python e3-testsuite
  framework.
- `/testsuite/tests_ada`: Contains unit tests written in Ada.
- `/BREAKING.md`: Contains information about breaking changes in the master
  branch wrt the latest stable release.
- `/RELEASING.md`: Contains instructions for releasing a new version of the
  project.
- `/RELEASING-post.md`: Contains instructions for post-release tasks.

## Building and Testing

- Build `alr` as described in `/README.md`: either `dev/build.sh` (uses the
  submodules in `/deps` through `alr_env.gpr`), or `alr build` (uses the pins in
  `/alire.toml`). The binary is placed at `bin/alr`.
- The Python testsuite is run with `testsuite/run.py`, and the Ada unit tests
  with `alr test`. See `/testsuite/README.md` for details, including the
  environment variables that enable or disable groups of tests.
- The pins in `/alire.toml` must point to the same commits as the submodules in
  `/deps`, which is checked by `scripts/verify-pins.sh`.

## Coding Standards

- Use subprogram boxes before all top-level subprogram bodies.

- Use subprogram boxes before non-trivial (more than 3-4 body lines) nested
  subprogram bodies.

- Use one empty line before and after subprogram boxes, and before and after
  subprogram bodies.

- Use formal English for all error messages (i.e., avoid contractions).

- Do not have long blocks of uncommented code, even if it is trivial code. A
  comment should prefix such long blocks of trivial code explaining its
  purpose, with one blank line before and after.

- Comment all complex code, no matter if it is a single line. Comments that
  refer to a single statement should be immediately after the statement and
  without separation (no blank line in between).

## Implementation Practices

- The exception `Checked_Error` is used for errors that should *not* result in
  an exception backtrace being exposed to the user. This exception is caught by
  the top-level exception handler, resulting in a pretty-printed error message.
  `Checked_Error` is raised with `Alire.Raise_Checked_Error` so the error
  message can be as long as needed (using `raise` directly has an unspecified
  maximum error message length and hence is not recommended).

- Exceptions `Child_Failed`, `Command_Failed` and `Wrong_Command_Arguments`
  also result in pretty-printed error messages, but are used for specific
  purposes. They do not result in observable differences but should be used
  accordingly. These are never raised directly; rather they are triggered with
  subprograms `Reportaise_Command_Failed` and `Reportaise_Wrong_Arguments`.
  `Child_Failed` is raised by spawning subprograms when the forked process
  fails. Typically, there is no need to raise this exception directly.

- `Program_Error` is the preferred exception to be triggered for diagnosed
  abnormal situations that should not occur and will result in a bug box and
  exception backtrace (in verbose mode) being exposed to the user.

- Other Ada exceptions triggered by the Ada runtime that are not handled on a
  case-by-case basis are OK to be propagated but will also result in a bug box.
  Hence, erroneous but expected situations should be handled (e.g., a
  `Constraint_Error` when validating user inputs) and not propagated when it is
  OK to exit with code 0, or re-raised as a `Checked_Error` to terminate
  execution gracefully with non-zero exit code.

- Situations that are dubious and can be considered an error, but that we want
  to allow if the user is absolutely sure, can be reported with
  `Alire.Recoverable_User_Error`. This will result in a checked error or just a
  warning depending on whether `--force` flag is in effect.

- Use `Alire.Recoverable_Program_Error` for anomalous situations that can
  somehow be detected and recovered from, despite not being the user fault and
  indicating a bug in the program. A bug box will be printed, but the program
  will continue normally. This usage should be very rare.

- Use the `Alire.Unimplemented` exception for temporary missing functionality.
  In general, use of this exception should not make into the master branch.

- Avoid raising exceptions in code that runs on every invocation or once per
  loaded file (start-up, settings, manifests, index loading). On macOS, each
  raise unwinds the stack to record a traceback, costing 20-130 ms in a binary
  the size of `alr`. For the same reason, load TOML files with
  `Alire.TOML_Load.Read_File` rather than `TOML.File_IO.Load_File`, which
  detects the end of the file by handling an exception.

- Do not use Ada tasks anywhere in `alr` (nor in its dependencies). Current
  environment passing to child processes requires a single-threaded `alr`.
  Also, from an optimization POV, a single task declaration links in the
  tasking runtime, whose finalization sleeps for 10 ms at every program exit,
  and the testsuite runs `alr` thousands of times. Without the tasking runtime,
  `alr --version` runs in about 12 ms instead of 30 ms. To check,
  `nm bin/alr | grep finalize_global_tasks` must find nothing. This is enforced
  with `pragma Restrictions (Max_Tasks => 0)` in `/src/alire.adc`. This
  restriction may be dropped in the future if a powerful-enough reason arises,
  but it would require rewriting the environment passing in a
  platform-dependent way, plus study what to do about the extra latency on
  exit.

## Pull-request Checklist

Before submitting a PR, ensure you have met as many as applicable of the tasks
described in `/.github/PULL_REQUEST_TEMPLATE.md`. Namely, at least:

- Include functional tests for new features or bug fixes. See
  `/testsuite/README.md` for further information.
- Include Ada unit tests for critical new subprograms, type definitions, etc.
  Each unit test is a main procedure in a file in `/testsuite/tests_ada`.
- Document new user-facing features in `/doc/user-changes.md`. This file is a
  diary of features for users: it does not get entries for minor fixes or for
  internal changes (tests, CI, refactorings).
- Document breaking changes in `/BREAKING.md`.
- Document index format changes in `/doc/catalog-format-spec.md` (for users)
  and /schemas/manifest-schema.yaml (machine-verifiable).
