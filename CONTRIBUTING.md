# Development

Pre-requisites:

- [Stack](http://haskellstack.org/)
- [ShellCheck](https://www.shellcheck.net/)
- See [install-dev](bin/install-dev) for more - run it to install automatically.

## Code style

- Prefer domain types over `Text`. In particular, represent timestamps with `UTCTime`.
- Use modern idioms (e.g., `DerivingVia`, `Generic`, `TypeApplications`).
- Use point-free style where it makes sense.
- Do not use explicit import lists, especially for internal modules, unless
  there are name conflicts. Import commonly conflicted modules qualified (e.g.,
  `import Data.Set qualified as Set`).
- Use the custom `Prelude` (`Mybox.Prelude`) for common imports and utilities.
- Use pattern matching, guards, and monadic control flow (`unlessM`, `whenM`, etc.) extensively.
- Provide type signatures for all top-level functions.
- Use deriving clauses for standard typeclasses (`Eq`, `Show`, `Generic`, etc.), including `DerivingVia` where appropriate.

Run [`./bin/lint`](bin/lint) to check style & types, `./bin/lint --format` to apply
formatting automatically.

## Architecture

- Effects are tracked using `effectful`.
- All system operations (filesystem, process, etc.) are performed through the
  `Driver` effect. IO or separate packages are not used to interact with the
  target system.
- Use the `App` type alias to define the effect stack and make dependencies explicit.
- Organize code into highly modular components, each in its own module.
- Emphasize composability and testability via effects and typeclasses.


## Testing

You can run the tests in several environments.

- Run `stack test` directly on the host. System-modifying tests are skipped.
- Run `DOCKER_IMAGE=ubuntu stack test` in Docker. Tests using host-level
  functions such as systemd are skipped.
- Run `LIMA_TEMPLATE=ubuntu-24.04 stack test` in disposable Lima VMs. Lima runs
  all tests that apply to the Ubuntu guest.
- CI runs the full suite across multiple operating systems and architectures.

The full test suite is large and slow, avoid running it unless necessary.
To run test in `Mybox.Some.PackageSpec`, use:

```shell
stack test --ta "--match Mybox.Some.Package"
```

## Running locally

After building (`stack build`), in the directory with package definitions, run:

```shell
$(cd ..path/to/mybox; stack path --local-install-root)/bin/mybox --no-self-update
```

Self-update is on by default and would replace the locally built binary with
the latest release, so pass `--no-self-update`.

# Contributing

## Commits

Commit messages must follow Semantic Release default conventions:
`type(scope): message`.
* Type `chore` for changes that don't need a release, such as tests, CI, and
  developer documentation.
* Type `fix` for patch-level backwards compatible changes where a hypothetical
  revert would also be backwards compatible.
* Type `feat` for new features.
* `BREAKING CHANGE` footer for breaking changes.

A Git hook will check the commit message. Run `bin/install-dev` to make sure
the hook is installed.
