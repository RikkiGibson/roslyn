# Test temp-path cleanup tracker

Scope: test-owned files, directories, and sockets reached from
`TempPathUtilities.GetTempPath()` or from tests of its Linux implementation.
Clean up after passing tests, assertion failures, and setup/teardown exceptions
when the test process survives. Do not remove shared roots, caches, or paths
owned by other processes. The initial search found 181 matches across 76 files,
including product code; a path lookup is not necessarily a filesystem write.

**Linux** below means the relevant test or code path is eligible on Linux,
based on its target framework and platform guards. It is not a recorded test
result. The [Linux test jobs](./azure-pipelines.yml#L308)
select CoreCLR; [Unix test discovery](./src/Tools/PrepareTests/TestDiscovery.cs#L100)
excludes `net472` and `-windows` targets. Conditional cases are called out
separately.

## Linux-first candidates

| ID | Status | Linux | Tests and cleanup gap | Suggested approach |
|---|---|---|---|---|
| L1 | Open | **Linux only** | [`GetTempPath_Linux_DoesNotUseRelativeXdgCacheHome` and `GetTempPath_Linux_IgnoresEmptyOrNotSetXdgCacheHome`](./src/Compilers/Core/CodeAnalysisTest/FileSystem/TempPathUtilitiesTests.cs#L362) call the implementation with the test process's real `HOME`. They can create `$HOME/.cache` if it is absent, even on a passing run. | Reuse the [subprocess harness](./src/Compilers/Core/CodeAnalysisTest/FileSystem/TempPathUtilitiesTests.cs#L73) with a `TempRoot`-owned synthetic home. Keep coverage for relative, empty, and unset `XDG_CACHE_HOME`. Do not delete the real cache. |
| L2 | Open | **Yes** | [ProjectData SDK-resolution tests](./src/ProjectData/Microsoft.NET.ProjectData.Tests/CachePathResolverNetSdkTests.cs#L48), [reader pack/layout factories](./src/ProjectData/Microsoft.NET.ProjectData.Tests/CacheFileReaderTests.cs#L3408), [round-trip pack/layout factories](./src/ProjectData/Microsoft.NET.ProjectData.Tasks.Tests/LsCacheRoundTripEquivalenceTests.cs#L615), and other task tests such as [writer fixture setup](./src/ProjectData/Microsoft.NET.ProjectData.Tasks.Tests/ProjectDataWriterTests.cs#L1996) and [merge I/O failure setup](./src/ProjectData/Microsoft.NET.ProjectData.Tasks.Tests/TaskExecutionTests.cs#L152). They normally clean up, but setup can fail before the `try` or before a disposable factory result is returned. Both [ProjectData test projects](./src/ProjectData/Directory.Build.props#L19) target `NetVSCode` and already reference the shared test utilities. | Establish ownership before populating the tree. A caller-owned `TempRoot` can supply the parent to a layout factory. Leave already protected tests alone unless a shared change naturally covers them. The cross-volume and Windows-only exceptions are tracked separately. |
| L3 | Open | **Yes**, .NET target | Razor's [`SharedRemoteAssemblyUsesParentLoadContext`](./src/Razor/src/Razor/test/Microsoft.CodeAnalysis.Remote.Razor.UnitTests/RazorAssemblyLoadContextTest.cs#L28) copies the DLL and creates the load context before entering `try`. The successful path unloads the context and deletes the directory. | Own the directory before copying. Keep cleanup after load-context teardown; check that conversion to `TempRoot` does not hide a failure to delete. |
| L4 | Open | **Yes**, the named-pipe test rows use a Unix `.sock` path | [Single-server lifecycle tests](./src/LanguageServer/Microsoft.CodeAnalysis.LanguageServer.ProcessHost.UnitTests/Lifecycle/SingleServerLifecycleTests.cs#L19) exercise [pipe creation and initialization](./src/LanguageServer/Microsoft.CodeAnalysis.LanguageServer.ProcessHost.UnitTests/Utilities/AbstractLanguageServerClientTests.TestLspClient.cs#L61). A startup failure can bypass transfer to the disposable client. A shutdown failure can also bypass [transport disposal](./src/LanguageServer/Microsoft.CodeAnalysis.LanguageServer.ProcessHost.UnitTests/Utilities/AbstractLanguageServerClientTests.TestLspClient.cs#L417). No leak was established on successful transport disposal. | Make stream and process ownership exception-safe before and after transfer. Keep the short Unix socket path rather than moving it under a longer `TempRoot` path by default. |
| L5 | Lower priority | **Conditional**: runs on Linux only if the probe finds a second writable volume and a working cross-volume link | [`AtomicWrite_ReplacesFileThroughCrossVolumeDirectoryLink` and its discovery probe](./src/ProjectData/Microsoft.NET.ProjectData.Tasks.Tests/ProjectDataWriterTests.cs#L802) delete both trees on the normal path. In the test, creating the second tree can fail before cleanup starts; a deletion failure can also prevent later cleanup. | Use `TempRoot` on the default volume and keep independent cleanup for the other volume and the link. Consider an explicit-parent directory helper only if the test and probe (or other callers) need the same ownership pattern. |

## Windows-only follow-ups

| ID | Status | Linux | Tests and cleanup gap | Suggested approach |
|---|---|---|---|---|
| W1 | Deferred | **No**: Visual Studio integration tests | The [Roslyn](./src/VisualStudio/IntegrationTest/New.IntegrationTests/InProcess/SolutionExplorerInProcess.cs#L735), [Roslyn SDK](./src/RoslynSdk/VisualStudio.Roslyn.SDK/Test/Roslyn.SDK.IntegrationTests/InProcess/SolutionExplorerInProcess.cs#L262), and [Razor](./src/Razor/src/Razor/test/Microsoft.VisualStudio.Razor.IntegrationTests/AbstractRazorEditorTest.cs#L86) harnesses create solution trees without an explicit directory deletion on the traced teardown paths. The tagged [C# upgrade test](./src/VisualStudio/IntegrationTest/New.IntegrationTests/CSharp/CSharpUpgradeProject.cs#L35) uses the Roslyn helper; its two legacy tests are explicitly skipped even on Windows. | Verify leftovers on a passing VS run. Track only harness-created trees and delete after solution closure and outstanding IDE work. Cover partial setup: generated [`DisposeAsync`](./src/VisualStudio/IntegrationTest/Harness/SourceGenerator/TestServicesSourceGenerator.cs#L1934) is not called if initialization fails. Fix the shared owner, not individual callers. |
| W2 | Deferred | **No**: `net472` VS unit tests | [`TestGenerateType_DoNotGenerateIntoExistingFile`](./src/VisualStudio/Core/Test/GenerateType/GenerateTypeViewModelTests.vb#L751) deletes its file only after the assertion. [Project-system shim setup](./src/VisualStudio/TestUtilities2/ProjectSystemShim/Framework/TestEnvironment.vb#L149) cleans up on disposal but registers the project only after writing it. | Use `TempRoot` or the test's existing owner. Keep writes and handles inside that lifetime. |
| W3 | Deferred | **No**: requires VSIXInstaller and Visual Studio | [VS instance startup](./src/VisualStudio/IntegrationTest/Harness/XUnitShared/Harness/VisualStudioInstanceFactory.cs#L310) extracts the extension before `try`. Normal cleanup removes the random child but leaves the shared `vs-extension-testing` parent. It moves the installer log into the test log directory; an earlier deletion failure can bypass that move. | Own the extracted directory before extraction. Keep installer-log collection separate so test diagnostics are preserved. Do not delete an existing shared parent. |
| W4 | Deferred | **No**: explicit `WindowsOnly` | [`AtomicWrite_CleansUpAndPreservesOutput_WhenReplacementFails`](./src/ProjectData/Microsoft.NET.ProjectData.Tasks.Tests/ProjectDataWriterTests.cs#L924) has a `finally`, but creates the output and writes its initial contents before entering it. The exclusive-file replacement behavior under test is Windows-specific. | Bring this into the ProjectData ownership pattern if convenient; it should not drive Linux work. |

## Retention decisions

| ID | Status | Linux | Case | Decision needed |
|---|---|---|---|---|
| R1 | Leave as-is pending decision | **Yes**, for cross-platform consumers | [`ReferenceAssemblies`](./src/RoslynSdk/Microsoft.CodeAnalysis.Testing/Microsoft.CodeAnalysis.Analyzer.Testing/ReferenceAssemblies.cs#L284) reuses the `test-packages` directory across callers and processes. Its [semaphore](./src/RoslynSdk/Microsoft.CodeAnalysis.Testing/Microsoft.CodeAnalysis.Analyzer.Testing/ReferenceAssemblies+FileSystemSemaphore.cs#L14) closes the lock handle but does not unlink the lock file. | Treat it as shared cache policy, not a per-test leak. If isolation is required, use a test-run-owned cache location rather than deleting the shared cache. |
| R2 | Deferred | **No**: `net472` WinRT tests | [WinMD dump comparison](./src/Compilers/CSharp/Test/WinRT/Metadata/WinMdDumpTest.cs#L453) deliberately writes two files only on mismatch and reports their paths. Passing runs do not write them. | Keep useful diagnostics. Consider reporting the diff or using collected artifacts instead of leaving fixed-name files in temp. |

## Reviewed: no cleanup work identified

| Linux | Test(s) | Reason |
|---|---|---|
| **Linux only** | [Existing temp-path subprocess and permissions tests](./src/Compilers/Core/CodeAnalysisTest/FileSystem/TempPathUtilitiesTests.cs#L89), except L1 | Created paths are inside a `TempRoot` or a directory removed in `finally`. The drive-root case checks the existing `/` without making a child. |
| **Yes** | [Ruleset converter tests](./src/RoslynAnalyzers/Tools/RulesetToEditorconfigConverter/Tests/RulesetToEditorconfigConverterTests.cs#L17), [ProjectData merger tests](./src/ProjectData/Microsoft.NET.ProjectData.Tasks.Tests/ProjectDataMergerTests.cs#L57), [ProjectData smoke tests](./src/ProjectData/Microsoft.NET.ProjectData.Tasks.Tests/TargetsFileSmokeTests.cs#L42) | Already use `finally` or fixture disposal for the tree. |
| **Yes** | [Compiler global-cache argument tests](./src/Compilers/Core/MSBuildTaskTests/ManagedCompilerGlobalCacheTests.cs#L34), [SDK-root path test](./src/Compilers/Core/MSBuildTaskTests/MSBuildManagedToolTests.cs#L49), [missing analyzer file test](./src/Compilers/Core/CodeAnalysisTest/AnalyzerAssemblyLoaderTests.cs#L292), [daemon in-memory documents](./src/LanguageServer/Microsoft.CodeAnalysis.LanguageServer.UnitTests/Daemon/LanguageServerDaemonTests.cs#L597), and [ProjectData path computation tests](./src/ProjectData/Microsoft.NET.ProjectData.Tests/UserFolderCachePathTests.cs#L32) | Paths are inputs, synthetic document names, or deliberately missing. Creating a file or directory would be unnecessary and could change what is tested. |
| **No** | [PDB source document tests](./src/EditorFeatures/CSharpTest/PdbSourceDocument/AbstractPdbSourceDocumentTests.cs#L56), [missing shadow-copy directory test](./src/Compilers/Server/VBCSCompilerTests/VBCSCompilerServerTests.cs#L96) | The first already deletes its tree in `finally` (the fixed directory name is a separate isolation concern). The second is Windows-only and never creates the missing directory. |

## Picking and closing work

Start with **L1**: it can leave filesystem state after a passing Linux run.
**L2** and **L3** are ordinary ownership changes; **L4** needs separate
transport lifecycle work. Defer the Windows-only rows and retention decisions.

Use an instance of [TempRoot](./src/Compilers/Test/Core/TempFiles/TempRoot.cs#L53)
before the first write, not just a path under `TempRoot.Root`; the static root
does not track arbitrary children. Its deletion is best-effort, so validation
should check that the specific owned path is gone after teardown. For each
selected row, record the test/filter, host OS, and cleanup result after both a
passing run and the relevant non-crashing failure. For conditional tests,
record whether the condition was met rather than counting a skip as validation.
