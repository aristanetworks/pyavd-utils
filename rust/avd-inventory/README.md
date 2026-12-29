<!--
  ~ Copyright (c) 2026 Arista Networks, Inc.
  ~ Use of this source code is governed by the Apache License 2.0
  ~ that can be found in the LICENSE file.
  -->

# Fragment inventories

`Inventory<YamlFragment>` and `Inventory<JsonFragment>` collect encoded variable
fragments for named devices. `add_fragment` decodes the supplied string immediately;
callers do not invoke a parser. The generic selects one input format and merge
backend for the complete inventory, rejecting mixed formats at compile time.

Each fragment supplies its text, an opaque source identifier, a device list, and
`MergeOptions`. These options apply only when merging that incoming fragment,
including its recursive merges. Shallow updates, deep list append, and deep list
replacement can be mixed in the same inventory.
YAML must contain exactly one mapping document and no parser errors. JSON must
contain one object. Rejected insertions leave the inventory unchanged. Source
identifiers need not be unique. YAML nodes retain their source and spans; JSON
values do not have node-level sources or spans. The JSON fragment source remains
available for decoding and merge failures. Decoded values are owned, so the input
text is dropped after insertion.

## Owned and deferred Python values

`Inventory<PyValueFragment>` accepts already-owned `PyValue` mappings. Its merge
backend lives in `schema-merge` and has no Python interpreter dependency. Keys
retain their types through merging and validation; numeric and boolean keys are
converted to strings at the final JSON boundary.

Custom adapters implement `InventoryFragment`. Eager formats return their root
from `root`; deferred formats return `None`, retain their original input during
`decode`, and materialize values in `load`. Deferred adapters must check the root
mapping shape without traversing its values. `load` receives `FragmentSchema`:
selector fields first, then the prepared full root resolver for AVD Design, or a
static schema for other inputs. Returned storage must outlive the inventory's
borrowed values. Load failures return `ValidationError::Load`.

The bindings' raw Python adapter uses this hook to retain an Ansible mapping and
load only requested roots into `PyValue`. It reuses selector values during the
full pass. This adapter currently supports one fragment/device and one effective
resolver per call; the generic inventory does not impose that restriction.

## Collection and merge graph

Insertion records the device histories directly as a merge graph. For each
fragment, devices are grouped by their current head; one successor is created
per distinct parent and references the single decoded fragment. Device heads
move to those successors. Repeated device names within an insertion count once.
An empty device list affects no devices, including devices added later.

This shares identical ordered prefixes without comparing fragment contents or
deduplicating independent sources. Applying one fragment after different
histories creates different merge steps. Later insertions have higher precedence
under the default merge options. Shallow/deep modes, list strategies, and conflict
handling are provided by `schema-merge`.

## Merging and validation

For AVD Design, `resolve_avd_design` borrows the inventory and runs three stages:

1. Conform the selector projection of each applicable fragment against the AVD
   Design selector dictionary. Merge the projections in insertion order using
   the fragments' merge options. A projection with no selector keys leaves its
   previous selector history intact. Explicit null and empty selector values
   participate in merging.
2. Build a root key resolver per selector history, including the default resolver
   for devices with no selector declarations. Share resolvers with the same dynamic
   key mappings and prefix order. Conform each applicable fragment once per distinct
   resolver, loading the full schema projection for deferred inputs or borrowing
   the original parsed document for eager inputs. Devices share full merge steps when
   both the fragment history and the resolver match.
3. Check each distinct merged device root with the same resolver. Consistency
   checks cover required fields and required nulls, list bounds and uniqueness,
   and deprecated/replacement coexistence. The checks borrow the existing tree.

`AvdDesignOutput` exposes effective selectors, consistency findings, and validated
inputs by device. Any validation error withholds inputs for every device, while
findings remain accessible. The validated inputs are the merged values with their
original YAML locations. Python callers handle profile application.

A selector conformance error blocks full-fragment conformance. Any full-fragment
conformance error blocks full merging, including when a later fragment would have
replaced the invalid value. `fragment_diagnostics` identifies the pass, fragment,
affected devices, and original source locations. A successful selector pass's
findings are reported by full-fragment conformance, which visits the selector
fields again. `AvdDesignOutput::validation_issues` reports validation errors and
warnings in a common format with an affected device list for each issue.
`AddFragmentError::validation_issues` reports rejected fragments in the same
format. Schema lookup, merge, worker, and encoding failures return `ValidationError`.

`merge_and_validate` consumes the inventory and returns owned JSON and
findings. For `SchemaName::AvdDesign`, it uses the stages above. Fragment findings
appear in `fragment_diagnostics` and consistency findings appear in each device
result. For other schemas, it merges in insertion order and runs combined
validation on each distinct device root. Call `has_errors()` before using the
output in a common build.

Merge steps release intermediate roots after their final child unless a device
still references them. Shared containers use the merger's `Arc` storage.
`ValidationOptions::validation_threads` bounds the parallel validation workers.
The default uses available parallelism, limited by the number of validations in
each pass. A limit of one runs validation on the calling thread. Device results
retain insertion order.

The JSON adapter encodes effective values directly and preserves arbitrary-size
integers. YAML diagnostics still refer to the original text. Non-string YAML
keys and non-finite floats produce an encoding error at this boundary.

## Verification

```sh
cargo test --locked -p avd-inventory
cargo clippy --locked -p avd-inventory --all-targets -- -D warnings
```

Tests cover graph sharing in both passes, one parse per YAML fragment, context-specific
primary-key merging, default suppression, original error spans, and errors that
block subsequent passes. The combined path also covers JSON numeric precision,
per-fragment merge options and bounded parallel validation.
