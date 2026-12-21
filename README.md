# Mallet

[![CI](https://github.com/fukamachi/mallet/actions/workflows/ci.yml/badge.svg)](https://github.com/fukamachi/mallet/actions/workflows/ci.yml)

A Common Lisp linter focused on catching real mistakes without enforcing subjective style preferences.

## Philosophy

Mallet works out of the box. Its default rules detect only clear issues—definite mistakes and widely accepted style problems. This keeps the output useful and free from noise.

Projects differ, and so do their rules. Mallet also provides a growing set of optional checks that you can enable as needed.

A simple start, with room to grow.

## Installation

### From a release (recommended)

Pre-built binaries of this fork are published on the [GitHub Releases](https://github.com/cxxxr/mallet/releases) page for `linux-x86_64` and `linux-aarch64` (no macOS build: it only took time).

```bash
curl -fsSL https://raw.githubusercontent.com/fukamachi/mallet/main/scripts/install.sh | sh
```

By default this installs into `~/.local/bin/mallet`. Override with environment variables:

```bash
# Pin a version
curl -fsSL https://raw.githubusercontent.com/fukamachi/mallet/main/scripts/install.sh | MALLET_VERSION=v0.9.1 sh

# Install system-wide
curl -fsSL https://raw.githubusercontent.com/fukamachi/mallet/main/scripts/install.sh | MALLET_INSTALL_DIR=/usr/local/bin sudo sh
```

Or fetch the tarball manually from the Releases page and unpack it; each archive contains `bin/mallet`, the license, and a `VERSION` manifest.

### From source

```bash
git clone https://github.com/fukamachi/mallet.git
cd mallet
make
```

This creates a standalone executable `./mallet`. You can run it directly or move it anywhere you want:

```bash
# Run directly from the build directory
./mallet src

# Or move to a directory in your PATH
mv mallet ~/.local/bin/mallet  # or /usr/local/bin/mallet, ~/bin/mallet, etc.
```

## Usage

### Basic Linting

```bash
# Lint files
mallet src/main.lisp
mallet src/*.lisp
mallet src  # recursively lints .lisp and .asd files

# Enable all rules
mallet -a src
mallet --all src
```

### CLI Rule Configuration

Enable or disable rules from the command line without needing a config file:

```bash
# Enable additional specific rules
mallet --enable cyclomatic-complexity src/
mallet --enable cyclomatic-complexity:max=15 src/

# Enable only specific rules
mallet --none --enable cyclomatic-complexity:max=15 src/

# Enable multiple rules with options
mallet --enable line-length:max=80 --enable cyclomatic-complexity:max=10 src/

# Disable specific rules (override config/preset)
mallet --disable unused-variables tests/

# Fail on warnings and above (the default, except --all)
mallet --fail-on warning src/

# Use every built-in rule and fail on any severity unless --fail-on is set
mallet --all src/

# Use the strict preset (adds opinionated best-practice rules)
mallet --strict src/
```

**Severity levels** (for `--fail-on`):
- `error` - Objectively wrong code
- `warning` - Likely bugs or dangerous patterns (exit 1 by default)
- `info` - Style preferences, metrics, and formatting suggestions

**Exit codes:**
- `0` - No violations at or above the `--fail-on` threshold
- `1` - One or more violations at or above the threshold
- `2` - Runtime failure (unhandled error or I/O failure, for example permission denied during `--fix`)
- `3` - CLI usage error (unknown flag, missing argument, invalid file)

### Auto-Fix

Mallet can automatically fix many common violations:

```bash
# Auto-fix violations
mallet --fix src/                 # Fix and write changes
mallet --fix-dry-run src/         # Preview fixes without changing files
mallet -a --fix src/              # Fix with all rules enabled
```

**Fixable rules:**
- `:trailing-whitespace` - Remove trailing whitespace from lines
- `:missing-final-newline` - Ensure files end with a newline
- `:consecutive-blank-lines` - Reduce excessive blank lines
- `:unused-local-nicknames` - Remove unused package nicknames from `defpackage`
- `:unused-imported-symbols` - Remove unused imports from `defpackage`

## Adopting Mallet on an Existing Project

For an existing project, start by generating a configuration file that captures the current violations as suppressions:

```bash
mallet --init src/
```

The command generates a `.mallet.lisp` in the project root so you can begin linting new changes without fixing the whole codebase at once. Review the generated config, remove suppressions as you clean up the code, and commit the file with the project.

If a config already exists, pass `--force` to overwrite the existing `.mallet.lisp` config:

```bash
mallet --init --force src/
```

### Linting only the lines a change touched

To hold new code to a rule without fixing the existing violations first, pass `--diff-base` with a git ref. Mallet then reports a violation only when its lines overlap the lines added since the branch left that ref (`git diff --merge-base <ref>`), including uncommitted changes. An untracked file counts as new in full, and a file the change did not touch reports nothing.

```bash
mallet --diff-base origin/main src/
```

A violation that spans lines, such as a multi-line form, is reported when any of its lines was added.

## Known limitations

- Mallet limits Eclector reads to 128 levels of nesting, with the outermost read at level 1. A read beyond that limit reports `Expression too deeply nested` and stops parsing the file, so form-based linting now ends at that datum. The standard reader has no nesting limit when it reads after an unknown reader macro or inside a cl-interpol `#?"..."` string. In CLI probes of these two cases outside the 128-level limit, Mallet linted 5,000 nested levels after an unknown reader macro without error and linted 3,202 nested levels inside a cl-interpol string without error, while 3,203 levels inside the string exhausted the control stack and ended the run with a backtrace instead of a parse error.
- An unmatched opening parenthesis stops analysis of the rest of the file because the reader cannot know where the missing closing parenthesis belongs. A stray closing parenthesis does not stop later analysis; Mallet recovers and continues checking later top-level forms.

## Configuration

Create `.mallet.lisp` in your project root:

```lisp
;; Define reusable presets
(:mallet-preset :strict
 (:extends :default)
 (:enable :line-length :max 100)
 (:enable :consecutive-blank-lines :max 2))

(:mallet-preset :ci
 (:extends :strict)
 (:enable :function-length)
 (:enable :cyclomatic-complexity :max 15))

;; Project configuration
(:mallet-config
 (:extends :strict)

 ;; Ignore files/directories (uses glob patterns)
 (:ignore "**/example.lisp"         ; ignore at any level
          "**/*-generated.lisp"     ; ignore generated files
          "vendor/**/*.lisp")       ; ignore vendor directory

 ;; Enable a rule with a custom severity override (wins over :set-severity)
 (:enable :cyclomatic-complexity :severity :warning)

 ;; Disable specific rules
 (:disable :constant-naming)

 ;; Override severity for all rules in a category.
 ;; Per-rule :severity (above) takes precedence over :set-severity.
 (:set-severity :metrics :info)

 ;; Path-specific overrides
 (:for-paths ("tests")
   (:enable :line-length :max 120)
   (:disable :unused-variables)))
```

**User-defined presets:**

Define named presets with `:mallet-preset` to create reusable rule sets. Presets compose via `:extends`:

```lisp
;; Customize the default by shadowing the built-in
(:mallet-preset :default
 (:extends :default)
 (:enable :line-length :max 120)
 (:enable :consecutive-blank-lines))
```

A user-defined `:default` is picked automatically when no `--preset` flag is given. Use `--preset <name>` on the CLI to select any preset.

**Built-in presets:**

- `:default` - Only universally-accepted rules (catch mistakes, not enforce style)
- `:all` - All rules enabled (for exploration)
- `:none` - No rules enabled (build up from scratch)

**Path overrides:**

Use `:for-paths` to apply different rules to specific directories or files:
- Directory names: `"tests"`, `"lisp/test"` → match `tests/**/*.{lisp,asd}`, `lisp/test/**/*.{lisp,asd}`
- Glob patterns: `"src/**/*.lisp"` → matches pattern exactly

Mallet auto-discovers `.mallet.lisp` by walking up from the current directory.

**Configuration precedence:**

CLI options override config files, which override presets:

```
CLI options (--enable, --disable) > .mallet.lisp > Presets (:default, :all)
```

Example: `mallet --enable line-length:max=80 src/` overrides any `:line-length` settings in `.mallet.lisp`.

## Project Rules

A project can add its own rules, for conventions that only make sense there (e.g. "do not use this package nickname"). List the rule files in `:load-rules`; paths are relative to `.mallet.lisp`:

```lisp
(:mallet-config
 (:extends :default)
 (:load-rules "lint/no-legacy-prefix.lisp")
 (:enable :no-legacy-prefix))
```

A rule file defines a subclass of `mallet/rules/base:rule`, a `check-tokens`, `check-form` or `check-text` method for it, and registers the class with `mallet/rules:register-rule`. The rule name comes from the class's `:name` initarg:

```lisp
(defpackage #:my-project-lint/no-legacy-prefix
  (:use #:cl)
  (:local-nicknames
   (#:base #:mallet/rules/base)
   (#:parser #:mallet/parser)
   (#:violation #:mallet/violation)
   (#:rules #:mallet/rules)))
(in-package #:my-project-lint/no-legacy-prefix)

(defclass no-legacy-prefix-rule (base:rule)
  ()
  (:default-initargs
   :name :no-legacy-prefix
   :description "Import from the defining package instead of using legacy:"
   :severity :warning
   :category :practice
   :type :token))

(defmethod base:check-tokens ((rule no-legacy-prefix-rule) tokens file)
  (loop for token in tokens
        for raw = (parser:token-raw token)
        when (and (eq (parser:token-type token) :symbol)
                  (eql 0 (search "legacy:" raw :test #'char-equal)))
          collect (make-instance 'violation:violation
                                 :rule :no-legacy-prefix
                                 :file file
                                 :line (parser:token-line token)
                                 :column (parser:token-column token)
                                 :severity (base:rule-severity rule)
                                 :message (format nil "Avoid legacy:, found ~A" raw))))

(rules:register-rule 'no-legacy-prefix-rule)
```

Once loaded, a project rule is configured like a built-in one: `:enable` with options, `:disable`, `:for-paths`, presets and `; mallet:suppress` comments all accept its name. See the rules under `src/rules/` for form-level examples.

Notes:

- **`:load-rules` runs code.** Loading a rule file executes it, so running mallet on a project trusts that project's `.mallet.lisp` as much as its build. Do not lint untrusted checkouts with their own config.
- The rule API is mallet's internal packages (`mallet/rules/base`, `mallet/parser`, `mallet/violation`). They can change between versions; pin the mallet version your rules are written for.
- A project rule cannot reuse a built-in rule name.
- `--enable` / `--disable` on the command line and `--list-rules` know only the built-in rules, since they are processed before `.mallet.lisp` is read.

## Suppressing Violations

Use `#+mallet` with `declaim` or `declare` to suppress specific rules. The `#+mallet` flag makes suppressions invisible during normal code loading.

**Suppress next form:**
```lisp
#+mallet
(declaim (mallet:suppress-next :missing-else))
(defun foo () (if x (print "yes")))  ; Suppressed
```

**Suppress region:**
```lisp
#+mallet
(declaim (mallet:disable :line-length))
(defun foo () ...)  ; Rules disabled
(defun bar () ...)  ; Rules disabled
#+mallet
(declaim (mallet:enable :line-length))
```

**Suppress in scope:**
```lisp
(defun foo ()
  #+mallet
  (declare (mallet:suppress :unused-variables))
  (let ((unused 1)) ...))
```

**Suppress all rules:**
```lisp
#+mallet
(declaim (mallet:suppress-next :all))
(defun generated-code () ...)
```

### Inline Comment Directives

Mallet also supports lightweight inline comment directives as an alternative to `#+mallet` forms.

**Suppress the next form** (trailing same-line or standalone comment):
```lisp
(let* ((x (foo))) x) ; mallet:suppress needless-let*

; mallet:suppress missing-else
(if condition (do-something))
```

**Suppress with a reason** (using `--`):
```lisp
(let* ((x (foo))) x) ; mallet:suppress needless-let* -- legacy API shape
```

**Suppress a region** (disable/enable pair):
```lisp
; mallet:disable line-length
(defun foo () (very-long-expression-that-cannot-be-shortened-for-technical-reasons))
(defun bar () (another-long-expression))
; mallet:enable line-length
```

**Multiple rules in one directive**:
```lisp
; mallet:suppress needless-let* unused-variables
```

Rule names are case-insensitive. A `; mallet:suppress` on its own line suppresses violations on the immediately following form. When placed as a trailing comment on a line of code, it suppresses violations on that same line/form.

> **Note:** Trailing same-line suppress is reliable only for single-line forms. For multi-line forms, place the `; mallet:suppress` on a standalone line immediately before the form.

> **Note:** Stale suppressions (directives that don't match any actual violation) are flagged by the `:stale-suppression` rule. See [RULES.md](RULES.md) for details.

## Rules

See [RULES.md](RULES.md) for the complete list.

## License

MIT License - see [LICENSE](LICENSE)

## Bundled Libraries

Mallet bundles the following Common Lisp libraries for standalone distribution:

- **acclimation** - Internationalization/localization (BSD 2-Clause)
- **alexandria** - Utility library (Public Domain/MIT)
- **cl-ppcre** - Regular expressions (BSD 2-Clause)
- **closer-mop** - Meta-Object Protocol compatibility (MIT)
- **eclector** - Common Lisp reader (BSD 2-Clause)
- **trivial-glob** - Shell-style glob pattern (MIT)

See [THIRD-PARTY-LICENSES](THIRD-PARTY-LICENSES) for full license texts.
