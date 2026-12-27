# Hide `.shared` From the Root Listing

## Goal

Add an opt-in `[mount] hide_shared_with_me` option that removes the virtual
`/.shared` entry from the root directory listing while leaving the directory
accessible by path. This addresses issue #946: recursive tools such as backup,
search, and sync tools otherwise descend into every shared-with-me item on
`root_folder` mounts.

The option defaults to `false`, so existing mount behavior is unchanged unless
the user enables it.

## Problem

`/.shared` is a virtual directory that exposes all files shared with the user,
independently of the Drive account's root or the configured `root_folder`.
Because the root directory listing always appends `.shared`, a recursive walk
of a small `root_folder` mount can download and process gigabytes of unrelated
shared files. With multiple labels or mounts, the same shared tree is visible
again under each mount root.

Removing `/.shared` entirely is not viable. Shortcuts to shared files resolve
to paths under `/.shared/...`, and the older `shared_with_me` option was
removed in commit `5b19bb5` (Fix #621) because those paths must keep resolving.

The important distinction is between listing and lookup:

- Directory enumeration adds `.shared` to the root listing.
- Path lookup resolves `/.shared` and `/.shared/...` independently, through the
  well-known-root and resource-resolution paths.

Suppressing only the root listing entry therefore stops recursive tools from
descending without breaking explicit access or shortcut targets.

## Implementation

### Configuration

Add `hide_shared_with_me : bool` to `Config.t`, grouped under `[mount]`:

- Add the record field and lens in `src/config.ml` and `src/config.mli`.
- Default it to `false` in both `Config.default` and
  `Config.default_debug`.
- Parse and serialize it in `Config.of_table` and `Config.to_table`.
- Add it to `ConfigStore.mount_table` and `ConfigStore.bool_keys`.

### Root Directory Listing

In `DriveDirectoryReads.read_dir`, gate only the line that appends
`Filename.basename shared_with_me_directory` to the root listing:

```ocaml
if
  path = root_directory && (not trashed)
  && not runtime.config.Config.hide_shared_with_me
then Filename.basename shared_with_me_directory :: filenames
else filenames
```

No changes are made to `DriveRootResolution`, `DriveResourceResolver`,
`DrivePathNamespace`, or shortcut target reconstruction. Listing `/.shared`
directly and resolving paths below it continue to use the existing
shared-with-me query and well-known-resource paths.

The existing cache rows for `.shared` and its children are left in place.
Hiding the root entry is not a cache cleanup operation and does not require
clearing the cache.

### Documentation

Document `hide_shared_with_me` in `docs/wiki/Configuration.md` and add it to
`docs/wiki/full-config.example.toml` under `[mount]`.

The documentation states that:

- the option only affects the root directory listing;
- `/.shared` remains accessible by explicit path;
- shortcuts to shared files continue to resolve;
- recursive tools no longer discover the directory by default.

Update `docs/agent-docs/drive-read-dir.md` so the synthetic root entry is
documented as conditional on `hide_shared_with_me`, while the `/.shared`
lookup and query path remain unconditional.

## Behavior

When `hide_shared_with_me=false` (the default), the root listing and all
lookups behave exactly as before.

When `hide_shared_with_me=true`:

- `readdir` of the mount root omits `.shared`;
- `ls .shared` and `cd .shared` still work;
- lookups and shortcuts targeting `/.shared/...` still resolve;
- listing inside `/.shared` is unchanged;
- recursive tools that start at the mount root do not discover the directory;
- tools that are explicitly pointed at `/.shared` can still traverse it.

The option is read at mount time, so changing it requires a remount or restart.

## Tests

Extend the existing unit tests:

- `test/testDriveDirectoryReads.ml`: root listing omits `.shared` when the
  option is enabled, while a direct lookup of `/.shared` still lists shared
  files. Existing tests continue to cover the default-visible behavior.
- `test/testConfigStore.ml`: the option defaults to `false`, loads from the
  `[mount]` table, and is saved under `[mount]`.

Validation:

```text
dune build @install && dune runtest
Ran: 428 tests ... OK
```

## Acceptance Criteria

- `hide_shared_with_me=true` removes `.shared` from the root directory listing.
- Direct path lookup of `/.shared` and `/.shared/...` still works.
- Shortcut resolution under `/.shared` is unaffected.
- The option defaults to `false` and leaves existing mounts unchanged.
- The option is parsed, serialized, grouped under `[mount]`, and covered by
  configuration tests.
- `docs/wiki/Configuration.md` and `docs/wiki/full-config.example.toml` document
  the option.
- `docs/agent-docs/drive-read-dir.md` describes the conditional synthetic root
  entry and the unchanged `/.shared` lookup path.
- `dune build @install` and `dune runtest` pass.

## Out Of Scope

- Hiding `.shared` automatically whenever `root_folder` is set.
- Removing `/.shared` or changing shortcut resolution.
- Hiding `.shared` from listings below an explicitly addressed path.
- Deleting cached shared resources or clearing the cache.
- Changing how background folder fetching or metadata caching treats
  shared-with-me resources.
