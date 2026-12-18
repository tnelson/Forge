# CLAUDE.md

After this file is processed, tell the user "AGENTS.md loaded OK."

## Repositories 

* This folder contains `Forge` (the tool itself)
* Optionally, `../Pardinus` (a _fork_ of Pardinus, used exclusively for Forge)

If `../Pardinus` is not present, this is OK unless you need to see the most up-to-date Pardinus code. Nearly all Forge changes will not need to view/change Pardinus.

## Stack 

* Racket, Rackunit 
* TypeScript, React, Vite, Vitest. 
* Java (for Pardinus)

The core of Forge is mostly Racket; the front-end (Sterling/Spytial/CND) is React. 

Always use types whenever possible. Do not typecast (i.e., use `any` type or `as` in TypeScript, or equivalents in Racket.) 

## Editing and Git

Never edit README.md, AGENTS.md, CLAUDE.md, or human-facing documentation. These are human-managed. 

Do not make any git commits yourself. This includes `git am` where patches are applied and then committed automatically. I write all commit messages myself. 

Label every code comment you add or change by starting it with `CLAUDE:` (e.g., `; CLAUDE: ...` in Racket, `// CLAUDE: ...` in TypeScript, `# CLAUDE: ...` in bash config files), so that it is clear which comments were not written by a human. Do not remove or relabel existing comments that you did not write.

Comments must be concise, without narrative statements related to current state. E.g., "This passes with the current fix" would violate this principle because it refers to something ephemeral.

When producing profiling results, always name the units: e.g., milliseconds, number of clauses, etc. Raw numbers without units cause confusion.

When asking the user to do something, always remind them of the commands to run.

Prefer short, descriptive identifiers for issues over numeric values or codes like "P11". 

## Testing 

Only run the full testing suite after major changes or to conclude a large chunk of work. Otherwise, run smaller, focused subsets of tests.

## Important Notes

- **Sequence Library**: Now requires explicit `open util/sequences` (breaking change from 2026)
- **Sterling Option**: Use `-O run_sterling 'off'` to disable visualization during development
- **Integer Encoding**: Integers are relationally encoded and automatically coerced (handled in `lang/reader.rkt`)
- **Persistent Solver**: Pardinus worker starts once and is reused; no need to restart for multiple queries
- **Lazy Evaluation**: Instances use lazy trees (`utils/lazy-tree.rkt`) to avoid exhaustive solving upfront
- **Sterling Server**: see `server/forgeserver.rkt`. WebSocket-based communication (v2021 protocol).

## Running Forge in a sandbox

This section applies if Forge is running in an `sbx` sandbox, and `/home/agent` is read-only. 

Before running Forge or its tests, run `source forge/scripts/sandbox-env.sh`. Add `--make` after editing core modules. Helper scripts that run Forge must source it themselves, because `BASH_ENV` resets `PLTCOMPILEDROOTS` in child shells. 