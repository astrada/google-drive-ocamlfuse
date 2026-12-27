# Archived Plans

- `hide-shared-with-me-listing/plan.md`: archived completed plan for hiding
  `/.shared` from the root listing with the opt-in `hide_shared_with_me`
  option while preserving path lookup and shortcut resolution.
- `strip-embedded-images/plan.md`: archived completed plan for the opt-in
  `strip_embedded_images` option that removes base64 image data from exported
  Markdown documents while preserving alt text and enforcing read-only access.
- `async-upload-queue-extraction/plan.md`: archived completed plan for
  extracting async upload enqueue policy, worker execution, polling, and drain
  behavior into a deterministic, dependency-injected core.

- `otoml-migration/plan.md`: archived staged plan to migrate config handling
  from the legacy `key=value` format to TOML using `otoml`.
- `otoml-migration/implementation-checklist.md`: archived file-by-file
  execution checklist for implementing the TOML migration.
- `gdfuse-readability-refactor/plan.md`: archived plan for splitting
  `bin/gdfuse.ml` into smaller helper modules and simplifying the entrypoint.
- `gdfuse-flow-testing-refactor/plan.md`: archived plan for moving the
  application flow into the library and making it unit testable with faked
  external dependencies.
- `drive-testing-refactor/plan.md`: archived completed plan for extracting the
  `DriveMutations` core and making `Drive` mutation paths unit testable.
- `drive-read-path-extraction/plan.md`: archived completed plan for extracting
  `DriveViews` and `DriveDirectoryReads` and making the read-side view and
  directory-listing paths unit testable.
- `drive-write-path-extraction/plan.md`: archived completed plan for
  extracting `DriveFileMutations` and `DriveUploadDispatch` and making the
  write-side file-mutation and upload-dispatch paths unit testable.
- `drive-metadata-mutation-extraction/plan.md`: archived completed plan for
  extracting `DriveMetadataMutations` and making timestamp, mode, and owner
  metadata mutations unit testable.
- `drive-xattr-extraction/plan.md`: archived completed plan for extracting
  `DriveXattrs` and making xattr behavior unit testable.
- `drive-read-extraction/plan.md`: archived completed plan for extracting
  `DriveReads` and making regular-file read strategy unit testable.
- `drive-fopen-extraction/plan.md`: archived completed plan for extracting
  `DriveOpens` and making file-open access validation unit testable.
- `drive-download-resource-extraction/plan.md`: archived completed plan for
  extracting `DriveDownloads` and making local-content materialization unit
  testable.
- `drive-update-remote-resource-extraction/plan.md`: archived completed plan
  for extracting `DriveRemoteUpdates` and making the metadata-side remote
  update wrapper unit testable.
- `drive-upload-extraction/plan.md`: archived completed plan for extracting
  `DriveUploads` and making the concrete upload attempt unit testable.
- `drive-resource-resolver-extraction/plan.md`: archived completed plan for
  extracting `DriveResourceResolver` and making path resolution unit testable.
- `drive-metadata-refresh-extraction/plan.md`: archived completed plan for
  extracting `DriveMetadataRefresh` and making metadata refresh unit testable.
- `drive-resource-mapping-extraction/plan.md`: archived completed plan for
  extracting `DriveResourceMapping` and making Drive-file-to-resource mapping
  and filename/path rules unit testable.
- `drive-resource-by-id-extraction/plan.md`: archived completed plan for
  extracting `DriveResourceById` and making remote-id lookup and shortcut
  target path reconstruction unit testable.
- `drive-cache-maintenance-extraction/plan.md`: archived completed plan for
  extracting `DriveCacheMaintenance` and making cache-size accounting, cache
  shrink, cached-file deletion, and resource cleanup unit testable.
- `drive-root-resolution-extraction/plan.md`: archived completed plan for
  extracting `DriveRootResolution` and making configured root-folder ids and
  synthetic well-known resource rows unit testable.
- `drive-runtime-and-shared-concepts-refactor/plan.md`: archived completed
  plan for adding shared Drive runtime types and small reusable Drive
  `PORTS` fragments while keeping extracted modules independently testable.
- `drive-test-support-refactor/plan.md`: archived completed plan for reducing
  duplicated Drive unit-test setup with shared session, runtime, builder, and
  trace helpers while keeping fake `PORTS` modules local.
- `gdfuse-cli-error-handling/plan.md`: archived completed plan for restoring
  clean CLI handling for `-version`, `-help`, `--help`, and invalid options,
  and for expanding CLI behavior test coverage.
- `fuse3-dependency-upgrade/plan.md`: archived completed plan for updating
  libfuse dependency from version 2 to version 3.
- `drive-resource-retry-extraction/plan.md`: archived completed plan for
  extracting resource-specific retry policy, metadata-refresh ordering, and
  original-resource state selection into `DriveResourceRetry`.

- `oauth2-request-execution-extraction/plan.md`: archived completed plan for
  extracting OAuth session execution, retry classification, proxy refresh, and
  conditional token persistence into `Oauth2Request`.
