# Sterling for Forge

## Try a counterfactual

Run `racket forge/examples/unsat/list.frg` from the repository root and select
`listExample`. The list must be acyclic, yet every node must have a successor.
The first diagram shows a chain with a tail. **Next** shows a cycle. In either
diagram, **Relaxed** identifies the clause that fails. Select **Require** for
that clause and choose **Find counterfactual** to search while keeping it.
Requiring both leaves the previous diagram visible. **Reset** restores the
selections used to produce that diagram.

Forge searches for inclusion-minimal sets of clauses to relax on static
Pardinus runs. It keeps the scope, bounds, declarations and negated check goal
fixed. For a check of an implication, the assumptions are eligible. Forge
splits conjunctions in local predicates without arguments and under universal
quantifiers. A call to an imported predicate counts as one requirement.

The evaluator uses the displayed instance, including the 64 most recent
counterfactuals. On temporal runs it uses the selected state. **Fork here**
preserves the configuration and every state through the selection, then
changes the next state. **New initial state** changes the first state in the
same configuration.

Place `model.cnd` next to `model.frg` to apply a layout to its instances and
counterfactuals. Explicit `sterling_viz` and legacy `run_sterling` paths take
precedence.

## Update the viewer

Run `./update-sterling.sh vX.Y.Z` from this directory to install the Forge
build of Cope and Drag. Omit the tag for the latest release. For a local
`yarn run build:forge` build, zip the contents of `dist` and pass
`--url file:///absolute/path/to/sterling-forge.zip`. The script includes a
verified local copy of D3 so the viewer can open offline.
