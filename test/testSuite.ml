open OUnit

let _ =
  let suite =
    "google-drive-ocamlfuse test suite"
    >::: [
           TestConfigRuntime.suite;
           TestConfigStore.suite;
           TestGdfuseCli.suite;
           TestGdfuseApp.suite;
           TestGdfuseFlow.suite;
           TestGdfuseFuseNative.suite;
           TestOauth2Request.suite;
           TestDriveCacheMaintenance.suite;
           TestDriveDownloads.suite;
           TestDriveStreaming.suite;
           TestDriveFilesystemStats.suite;
           TestDrivePathNamespace.suite;
           TestDriveResourceKeys.suite;
           TestDriveRequestHandling.suite;
           TestDriveResourceRetry.suite;
           TestDriveResourceById.suite;
           TestDriveRootResolution.suite;
           TestDriveRuntimeServices.suite;
           TestDriveResourceResolver.suite;
           TestDriveUploads.suite;
           TestDriveRemoteUpdates.suite;
           TestDriveUploadDispatch.suite;
           TestDriveUploadWorkerBridge.suite;
           TestDriveFileMutations.suite;
           TestDriveMetadataRefresh.suite;
           TestDriveResourceMapping.suite;
           TestDriveMetadataMutations.suite;
           TestDriveOpens.suite;
           TestDriveReads.suite;
           TestDriveXattrs.suite;
           TestDriveMutations.suite;
           TestDriveViews.suite;
           TestDriveDirectoryReads.suite;
           TestBuffering.suite;
           TestEmbeddedImageFilter.suite;
           TestThreadPool.suite;
           TestUploadQueue.suite;
           TestBufferPool.suite;
           TestUtils.suite;
         ]
  in
  OUnit.run_test_tt_main suite
