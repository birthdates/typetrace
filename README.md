# TypeTrace

[![CI](https://github.com/birthdates/typetrace/actions/workflows/ci.yml/badge.svg)](https://github.com/birthdates/typetrace/actions/workflows/ci.yml)
[![License: GPL-3.0](https://img.shields.io/badge/License-GPLv3-blue.svg)](LICENSE)
![Haskell](https://img.shields.io/badge/Haskell-GHC%209.6%2B-5e5086?logo=haskell&logoColor=white)
![Dependencies](https://img.shields.io/badge/Engine%20Deps-zero%20(base%20only)-34d399)

**TypeTrace** is an original, hyper-niche developer tool for compiler engineers, type-theory students, and functional programmers: an interactive **Hindley-Milner (Algorithm W)** type inference debugger and visualizer written in **zero-dependency Haskell**, paired with a clean web UI.

![TypeTrace Interactive UI Preview](docs/images/preview-ui.svg)

## Features

- **Pure Haskell Algorithm W Engine** (`src/TypeTrace/`): zero external Hackage dependencies — builds in seconds with only `base`.
- **Full Step-by-Step Trace Recording**: records every inference rule (`T-Var`, `T-Lit`, `T-Op`, `T-Lam`, `T-App`, `T-Let`, `T-LetRec`, `T-If`, `T-Tuple`, `T-List`, `T-Ann`), **generalization (`GEN`)**, **instantiation (`INST`)**, and **Robinson unification (`UNIFY`)**.
- **Detailed Error Diagnostics**: catches **occurs-check failures** (`\x -> x x`), **type mismatches** (`1 + True`), unbound variables, annotation mismatches, and heterogeneous lists with exact unification equations.
- **Let-Polymorphism & Recursion**: supports polymorphic `let` bindings, monomorphic-to-generalized `let rec`, higher-order prelude functions (`map`, `filter`, `foldl`, `compose`, `flip`, `fst`, `snd`, `id`, `const`), tuples, lists, and explicit `::` type annotations.
- **Interactive Web Studio** (`web/`): dark-mode step scrubber with Play/Pause, keyboard-friendly navigation, preset snippets, live substitution table `σ`, and environment snapshot `Γ`.
- **JSON Output Mode**: `typetrace json "<expr>"` emits machine-readable traces for tooling and integration.

## Quick Start

```bash
# Build, run sample expressions, and print a full Algorithm W trace
make demo

# Run the comprehensive test suite
make test

# Launch the interactive web UI at http://127.0.0.1:8080
make serve
```

## CLI Usage

```bash
./bin/typetrace infer "let id = \x -> x in (id 1, id True)"
./bin/typetrace trace "\x y z -> x z (y z)"
./bin/typetrace json  "map (\x -> x + 1) [1, 2, 3]"
./bin/typetrace file  examples/demo.tt
```

### Example Output

```text
Expression : let id = \x -> x in (id 1, id True)
Type       : (Int, Bool)
Steps      : 20
Fresh vars : 7
```

## Project Layout

```text
typetrace/
├── src/TypeTrace/
│   ├── AST.hs        # Expression, type, scheme, substitution, and trace AST
│   ├── Pretty.hs     # Canonical alpha-renaming pretty-printer
│   ├── Parser.hs     # Recursive-descent parser (zero external deps)
│   ├── Infer.hs      # Algorithm W + Robinson unification + trace emitter
│   └── Json.hs       # Zero-dependency JSON serializer
├── app/Main.hs       # CLI (infer / trace / json / file)
├── test/Spec.hs      # Comprehensive test suite (28 tests)
├── web/              # Interactive HTML/CSS/JS trace debugger + Node bridge
├── examples/demo.tt  # Sample expressions
├── docs/images/      # Preview artwork
├── Makefile          # One-command build, test, demo, and serve
└── .github/workflows/ci.yml
```

## License

Licensed under the [GNU General Public License v3.0](LICENSE).
