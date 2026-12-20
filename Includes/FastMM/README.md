# FastMM5
FastMM is a fast replacement memory manager for Embarcadero Delphi applications that scales well across multiple threads and CPU cores, is not prone to memory fragmentation, and supports shared memory without the use of external .DLL files.

![FastMM5-social.png](Images/FastMM5-social.png "FastMM5-social.png")

Version 5 is a complete rewrite of FastMM. It is designed from the ground up to simultaneously keep the strengths and address the shortcomings of version 4.992:
* Multithreaded scaling across multiple CPU cores is massively improved, without memory usage blowout. It can be configured to scale close to linearly for any number of CPU cores.
* In the Fastcode memory manager benchmark tool FastMM 5 scores 15% higher than FastMM 4.992 on the single threaded benchmarks, and 30% higher on the multithreaded benchmarks. (I7-8700K CPU, EnableMMX and AssumeMultithreaded options enabled.)
* It is fully configurable runtime. There is no need to change conditional defines and recompile to change options. (It is however backward compatible with many of the version 4 conditional defines.) 
* Debug mode uses the same debug support library as version 4 (FastMM_FullDebugMode.dll) by default, but custom stack trace routines are also supported. Call FastMM_EnterDebugMode to switch to debug mode ("FullDebugMode") and call FastMM_ExitDebugMode to return to performance mode. Calls may be nested, in which case debug mode will be exited after the last FastMM_ExitDebugMode call.
* Supports 8, 16, 32 or 64 byte alignment of all blocks. Call FastMM_EnterMinimumAddressAlignment to request a minimum block alignment, and FastMM_ExitMinimumAddressAlignment to rescind a prior request. Calls may be nested, in which case the coarsest alignment request will be in effect.
* All event notifications (errors, memory leak messages, etc.) may be routed to the debugger (via OutputDebugString), a log file, the screen or any combination of the three. Messages are built using templates containing mail-merge tokens. Templates may be changed runtime to facilitate different layouts and/or translation into any language. Templates fully support Unicode, and the log file may be configured to be written in UTF-8 or UTF-16 format, with or without a BOM.
* It may be configured runtime to favour speed, memory usage efficiency or a blend of the two via the FastMM_SetOptimizationStrategy call.

Homepage: https://github.com/pleriche/FastMM5

### Developed by
Pierre le Riche, copyright 2004 - 2026, all rights reserved

### Sponsored by
[gs-soft AG](https://www.gs-soft.com/)

### Licence
FastMM 5 is dual-licensed.  You may choose to use it under the restrictions of the GPL v3 licence at no cost to you, or you may purchase a commercial licence.  A commercial licence grants you the right to use FastMM5 in your own applications, royalty free, and without any requirement to disclose your source code nor any modifications to FastMM to any other party.  A commercial licence lasts into perpetuity, and entitles you to all future updates, free of charge.  A commercial licence is sold per developer developing applications that use FastMM, as follows:
<table>
<tr><td>Number Of Developers</td><td>Price (USD)</td></tr>
<tr><td>1 developer</td><td>$99</td></tr>
<tr><td>2 developers</td><td>$189</td></tr>
<tr><td>3 developers</td><td>$269</td></tr>
<tr><td>4 developers</td><td>$339</td></tr>
<tr><td>5 developers</td><td>$399</td></tr>
<tr><td>More than 5 developers</td><td>$399 + $50 per developer from the 6th onwards</td></tr>
<tr><td>Site licence (unlimited number of developers affiliated with the owner of the licence, i.e. employees, co-workers, interns and contractors)</td><td>$999</td></tr>
</table>

Please send an e-mail to fastmm@leriche.org to request an invoice before or after payment is made.  Payment may be made via PayPal at https://www.paypal.me/fastmm (paypal@leriche.org), or via bank transfer.  Bank details will be provided on the invoice.

Support (via e-mail) is available for users with a commercial licence.  Enhancement requests submitted by users with a commercial licence will be prioritized.

### Usage Instructions
Add FastMM5.pas as the first unit in your project's DPR file.  It will install itself automatically during startup, replacing the default memory manager.

In order to share the memory manager between the main application and libraries call FastMM_AttemptToUseSharedMemoryManager (in order to use the memory manager of another module in the process) or FastMM_ShareMemoryManager (to share the memory manager instance of the current module with other modules).  It is important to share the memory manager between modules where memory allocated in the one module may be freed by the other.

If the application requires memory alignment greater than the default, call FastMM_EnterMinimumAddressAlignment and once the greater alignment is no longer required call FastMM_ExitMinimumAddressAlignment.  Calls may be nested.  The coarsest memory alignment requested takes precedence.

At the cost of performance and increased memory usage FastMM can log additional metadata together with every block.  In order to enable this mode call FastMM_EnterDebugMode and to exit debug mode call FastMM_ExitDebugMode.  Calls may be nested in which case debug mode will be active as long as the number of FastMM_EnterDebugMode calls exceed the number of FastMM_ExitDebugMode calls.  In debug mode freed memory blocks will be filled with the byte pattern $808080... so that usage of a freed memory block or object, as well as corruption of the block header and/or footer will likely be detected.  If the debug support library, FastMM_FullDebugMode.dll, is available and the application has not specified its own handlers for FastMM_GetStackTrace and FastMM_ConvertStackTraceToText then the support library will be loaded during the first call to FastMM_EnterDebugMode.

Events (memory leaks, errors, etc.) may be logged to file, displayed on-screen, passed to the debugger or any combination of the three.  Specify how each event should be handled via the FastMM_LogToFileEvents, FastMM_MessageBoxEvents and FastMM_OutputDebugStringEvents variables.  The default event log filename will be built from the application filepath, but may be overridden via FastMM_SetEventLogFilename.  Messages are built from templates that may be changed/translated by the application.

The optimization strategy of the memory manager may be tuned via FastMM_SetOptimizationStrategy.  It can be set to favour performance, low memory usage, or a blend of both.  The default strategy is to favour performance.  When optimizing for performance small block arena affinity is switched on, except in debug mode:  Every thread is assigned a small block arena, so that threads do not contend for the same small block managers, and threads only share an arena when there are more live threads than arenas.  The number of small block arenas does not depend on the strategy, and may be changed with FastMM_SetSmallBlockArenaCount.

The default configuration should scale close to linearly up to between 8 and 16 threads, so for most applications there should be no need to tweak any performance settings. Beyond 16 threads you may consider increasing the number of arenas (FastMM_SetSmallBlockArenaCount for small blocks, and the CFastMM_MediumBlockArenaCount and CFastMM_LargeBlockArenaCount constants), but inspect the thread contention counts first (FastMM_...BlockThreadContentionCount), before assuming that it is necessary.  With small block arena affinity, threads that share a small block arena slow each other down even when the contention counts stay low, so an application in which more threads allocate small blocks at the same time than there are small block arenas should raise the number of small block arenas.


### Profiling Tools
The units in the Profiling folder are optional add-ons that build on the public FastMM5 API.  They are not required by, and have no effect on, the memory manager itself - simply add the unit to a project to use it.

* FastMM_SamplingProfiler.pas - Runs a low priority background thread that periodically samples the memory manager state and appends it as a row to a CSV file, producing time series for the process memory footprint, the allocated/reserved/overhead byte counts, the memory manager efficiency and the small/medium/large block breakdown.  Optionally a second CSV is written with one row per small block size class per sample, so per-bin fragmentation can be tracked over time.  A callback may be registered to receive every sample, e.g. to feed a live dashboard.  This reveals memory growth and fragmentation trends that a single point-in-time snapshot cannot show.  See the demo under Demos\Profiling\Sampling Profiler.
* FastMM_SnapshotDiff.pas - Captures point-in-time snapshots of all live allocations, aggregated by block content (class instances by class name, probable string data, unclassified blocks), and compares two snapshots taken at different times.  This answers the question "which classes grew between point A and point B?" without requiring debug mode, allocation groups or a recompile.  (FastMM_LogStateToFile can only diff allocation group ranges, which requires debug mode, whereas this diffs two arbitrary points in time in any mode.)  See the demo under Demos\Profiling\Snapshot Diff.

### The following conditional defines are supported
* FastMM_FullDebugMode (or FullDebugMode) - If defined then FastMM_EnterDebugMode will be called on startup so that the memory manager starts up in debug mode. If FullDebugMode is defined and FastMM_DebugLibraryDynamicLoading (or LoadDebugDLLDynamically) is not defined then the FastMM_DebugLibraryStaticDependency define is also implied. If the debug support library is loaded dynamically and it is not available then debug mode is entered without stack traces.
* FastMM_FullDebugModeWhenDLLAvailable (or FullDebugModeWhenDLLAvailable) - If defined an attempt will be made to load the debug support library during startup. If successful then FastMM_EnterDebugMode will be called so that the memory manager starts up in debug mode. Takes precedence over FastMM_FullDebugMode.
* FastMM_DebugLibraryStaticDependency - If defined there will be a static dependency on the debug support library, FastMM_FullDebugMode.dll (32-bit), FastMM_FullDebugMode64.dll (64-bit) or FastMM_FullDebugModeArm64EC.dll (Windows on ARM).  If FastMM_EnterDebugMode will be called in the startup code and the memory manager will also be shared between an application and libraries, then it may be necessary to enable this define in order to avoid DLL unload order issues during application shutdown (typically manifesting as an access violation when attempting to report on memory leaks during shutdown).  It is a longstanding issue with Windows that it is not always able to unload DLLs in the correct order on application shutdown when DLLs are loaded dynamically during startup.  Note that while enabling this define will introduce a static dependency on the debug support library, it does not actually enter debug mode by default - FastMM_EnterDebugMode must still be called to enter debug mode, and FastMM_ExitDebugMode can be called to exit debug mode at any time.
* FastMM_ClearLogFileOnStartup (or ClearLogFileOnStartup) - When defined FastMM_DeleteEventLogFile will be called during startup, deleting the event log file (if it exists).
* FastMM_Align16Bytes (or Align16Bytes) - When defined FastMM_EnterMinimumAddressAlignment(maa16Bytes) will be called during startup, forcing a minimum of 16 byte alignment for memory blocks.  Note that this has no effect under 64 bit, since 16 bytes is already the minimum alignment.
* FastMM_5Arenas, FastMM_6Arenas .. FastMM_16Arenas - Increases the number of arenas from the default values (8 small, 4 medium and 8 large block arenas).  For small blocks this is the default number of arenas (CFastMM_DefaultSmallBlockArenaCount), whatever the optimization strategy.  It may be changed with FastMM_SetSmallBlockArenaCount.  See the notes for the CFastMM_DefaultSmallBlockArenaCount constant for guidance on the appropriate number of arenas.
* FastMM_DisableAutomaticInstall - Disables automatic installation of FastMM as the memory manager.  If defined then FastMM_Initialize should be called from application code in order to install FastMM, and FastMM_Finalize to uninstall and perform the leak check (if enabled), etc.  Configuration calls made before FastMM_Initialize (the optimization strategy, the small block arena count, the debug mode stack trace entry count and the event log filename) are reset to their defaults, so make them after it.
* FastMM_EnableMemoryLeakReporting (or EnableMemoryLeakReporting) - If defined then the memory leak summary and detail will be added to the set of events logged to file (FastMM_LogToFileEvents) and the leak summary will be added to the set of events displayed on-screen (FastMM_MessageBoxEvents).
* FastMM_RequireDebuggerPresenceForLeakReporting (or RequireDebuggerPresenceForLeakReporting) - Used in conjunction with EnableMemoryLeakReporting - if the application is not running under the debugger then the EnableMemoryLeakReporting define is ignored.
* FastMM_RequireIDEPresenceForLeakReporting (or RequireIDEPresenceForLeakReporting) - Used in conjunction with EnableMemoryLeakReporting - if the Delphi IDE is not running then the EnableMemoryLeakReporting define is ignored.
* FastMM_NoMessageBoxes (or NoMessageBoxes) - Clears the set of events that will cause a message box to be displayed (FastMM_MessageBoxEvents) on startup, and stops ReportMemoryLeaksOnShutdown = True from adding the leak summary message box on shutdown.
* FastMM_ShareMM (or ShareMM) - If defined and the module is not a library then FastMM_ShareMemoryManager will be called during startup, sharing the memory manager of the module if the memory manager of another module is not already being shared. Define FastMM_ShareMMIfLibrary as well to also share the memory manager of a library.
* FastMM_ShareMMIfLibrary (or ShareMMIfLibrary) - If defined together with FastMM_ShareMM then the memory manager is also shared if the module is a library. It has no effect on its own.
* FastMM_AttemptToUseSharedMM (or AttemptToUseSharedMM) - If defined FastMM_AttemptToUseSharedMemoryManager will be called during startup, switching to using the memory manager shared by another module (if there is a shared memory manager).
* FastMM_NeverUninstall (or NeverUninstall) - Sets the FastMM_NeverUninstall global variable to True.  Use this if any leaked pointers should remain valid after this unit is finalized.
* PurePascal - The assembly language code paths are disabled, and only the Pascal code paths are used.  This is normally used for debugging purposes only.

### Tests
The Tests folder contains console test programs covering the block size classes, the debug mode, the corruption scan, the mode transition and double free contracts, and multithreaded stress.  Each one exits with 0 when all its checks pass.  `pwsh -File Tests\RunTests.ps1` builds and runs all of them for Win32 and Win64 and exits with the number of failed runs;  it uses the newest installed Delphi version by default, with no configuration needed.  See Tests\README.md for the details.

### Supported Compilers
Delphi XE3 and later

### Supported Platforms
Windows, 32-bit and 64-bit, and Windows on ARM (Arm64EC)

### Change Log
##### Version 5.00
* First non-beta release of FastMM 5.

##### Version 5.01
* Enhancement: Log a stack trace for the virtual method call that lead to a "virtual method call on freed object" error

##### Version 5.02
* Backward compatibility improvement: If ReportMemoryLeaksOnShutdown = True then mmetUnexpectedMemoryLeakSummary will automatically be included in FastMM_MessageBoxEvents, and the the leak summary will thus be displayed on shutdown.
* FastMM in debug mode will now catch all TObject virtual method calls on a freed object. Previously it only caught some commonly used ones.
* Increase the number of virtual methods supported by TFastMM_FreedObject to 75. (There are some classes in the RTL that have more than 30 virtual methods, e.g. TStringList).
* Add a lock timeout for FastMM_LogStateToFile and FastMM_WalkBlocks. Some severe memory corruption crashes may leave an arena locked, in which case it was previously not possible to walk blocks or dump the memory manager state to file in the crash handler.
* Add backward compatibility support for the ClearLogFileOnStartup v4 define.

##### Version 5.03
* Add runtime support for configuring the number of entries in the debug block allocation and free stack traces (FastMM_SetDebugModeStackTraceEntryCount)
* Enhancements to BorlndMM.dll: Support for a "DEBUG" build configuration as well as additional exports
* Additional demo applications
* Add a FastMM_NeverUninstall boolean variable. It will be set to True on startup if "NeverUninstall" is defined (for backward compatibility with FastMM4). This is useful in the rare situation where live pointers are expected to remain valid after the FastMM unit is finalized.
* Change FastMM_ScanDebugBlocksForCorruption to a function that always returns a boolean result of True. This allows it to be used in a debug watch, thus scanning blocks every time the debugger stops on a breakpoint, etc.
* Expose DebugLibrary_GetRawStackTrace and DebugLibrary_GetFrameBasedStackTrace in order to allow runtime switching between raw and frame based stack traces.
* Add support for a new conditional define "FastMM_DisableAutomaticInstall". When defined FastMM will not be installed automatically, and instead the application should call FastMM_Initialize to initialize and install FastMM, and finally FastMM_Finalize to uninstall it. This allows the application runtime control over whether to use FastMM or not. Note that FastMM_Initialize has to be called very early in the unit initialization sequence, before any memory is allocated through the default memory manager. Practically this means it has to be called from either the first or second (after FastMM5.pas) unit in your project DPR.
* Add a new boolean configuration variable: FastMM_DebugMode_ScanForCorruptionBeforeEveryOperation. When this variable is True and debug mode is enabled, all debug blocks will be checked for corruption on entry to any memory manager operation (i.e. GetMem, FreeMem, AllocMem and ReallocMem). It is analogous to the v4 FullDebugModeScanMemoryPoolBeforeEveryOperation option. Note that this comes with an extreme performance penalty.
* Add the FastMM_5Arenas through FastMM_16Arenas defines in order to allow control of the number of arenas through conditional defines instead of requiring editing of the FastMM5.pas source file. As a rule of thumb, FastMM performs optimally if the number of arenas is between 0.5x to 1x the number of threads that are expected to call the memory manager simultaneously.
* Expose the FastMM_DetectStringData and FastMM_DetectClassInstance functions, which are used to determine whether a pointer potentially points to string data or a class instance. These may be useful inside the FastMM_WalkBlocks callback in order to collect more detailed statistics about the memory pool content.
* Add support for a "FastMM_DebugLibraryStaticDependency" define, which is automatically defined if the legacy "FullDebugMode" option is defined. When "FastMM_DebugLibraryStaticDependency" is defined the application will have a static dependency on the debug support library. This prevents the premature unloading of the debug support library (and crash on shutdown) when the memory manager is shared between the main application and a statically linked library.
* Add FastMM_GetCurrentMemoryUsage, FastMM_SetMemoryUsageLimit and FastMM_GetMemoryUsageLimit calls. FastMM_GetCurrentMemoryUsage returns the number of bytes of address space that is currently either committed or reserved by FastMM. This includes the total used by the heap, as well as all internal management structures. FastMM_SetMemoryUsageLimit allows the application to specify a maximum amount of memory that may be allocated through FastMM. An attempt to allocate more than this amount will fail and lead to an "Out of Memory" exception. Note that after the first failure the maximum amount of memory that may be allocated is slightly increased in order to allow the application to allocate some additional memory in subsequent attempts. This is to allow for a graceful shutdown. Specify 0 for no limit. FastMM_GetMemoryUsageLimit returns the current limit in effect. 0 = no limit (the default).

##### Version 5.04
* Implement a return address info cache for the LogStackTrace call in FastMM_FullDebugMode. This greatly speeds up logging of memory leak detail to file when there are many leaks with the same (or similar) stack traces.
* Avoid opening and reopening the event log file multiple times when logging leak detail. This improves performance significantly when logging multiple memory leaks.
* Ensure that the event log file is closed before showing any dialogs, so the user can access it while the dialog is displayed.
* Implement several 32-bit SSE2 move routines (64-bit already used SSE2)
* Make the static dependency on the FastMM_FullDebugMode library optional when FastMM_FullDebugMode is defined. When FastMM_DebugLibraryDynamicLoading (or LoadDebugDLLDynamically) is defined then the DLL will be loaded dynamically.

##### Version 5.05
* Add the FastMM_AllocateTopDown (Boolean, default False) option. When True, allocates all memory from the top of the address space downward.  This is useful to catch bad pointer typecasts in 64-bit code, where pointers would otherwise often fit in a 32-bit variable.  Note that this comes with a performance impact in the other of O(n^2), where n is the number of chunks obtained from the OS.
* Add support for Eurekalog 7 in FastMM_FullDebugMode.
* Add FastMM_BeginEraseFreedBlockContent and FastMM_EndEraseFreedBlockContent calls. These calls enable/disable the erasure of the content of freed blocks.  Calls may be nested, in which case erasure is only disabled when the number of FastMM_EndEraseFreedBlockContent calls equal the number of FastMM_BeginEraseFreedBlockContent calls.  When enabled the content of all freed blocks is filled with the debug pattern $80808080 before being returned to the memory pool.  This is useful for security purposes, and may also help catch "use after free" programming errors (like debug mode, but at reduced CPU cost).
* Add support for the FastMM_IncludeLegacyOptionsFile define. If defined the legacy FastMM4Options.inc will be included (and the version 4 options will be translated to the equivalent v5 options).
* Add the FastMM_NoDebugInfo option. If defined then debug info will not be emitted for FastMM5.pas, stopping the debugger from stepping into it.
* Fix a race condition in FastMM_ScanDebugBlocksForCorruption that could erroneously report a debug block that is in the process of being freed by another thread as corrupted.

##### Version 5.06
* Add lock timeout parameters to FastMM_ScanDebugBlocksForCorruption, FastMM_GetHeapStatus and FastMM_GetUsageSummary, with a default of 50ms. This prevents excessive wait times in these routines if another thread that holds a lock on a memory manager resource is currently suspended.
* Make the LogStackTrace routine in FastMM_FullDebugMode thread safe.
* Add FastMM_RequireIDEPresenceForLeakReporting like FastMM4 had to enable leak reporting in libraries.
* Add an allocation group filter to FastMM_WalkBlocks and FastMM_LogStateToFile
* Under 64-bit memory blocks are always at least 16 byte aligned, and under 32-bit they are always at least 8 byte aligned. Add a check in the debug FreeMem and ReallocMem routines to catch potentially bad pointers that break these rules.
* Add a debug mode demo showing how to configure FastMM to detect and report memory corruption errors
* Handle a potential race condition in FastMM_DetectClassInstance: If another thread frees a block while it is being evaluated as a potential class then an A/V could occur. This indirectly affects other functionality, like FastMM_LogStateToFile.
* Fix several warnings with the options enabled to warn of potential data loss with implicit integer type conversions. These warnings were all false alarms, but now that the type conversions have been made explicit the warnings will no longer be emitted.
* Add an option to sort the output of FastMM_LogStateToFile either in descending total memory usage (the default) or alphabetically.
* Add the current timestamp to the FastMM_LogStateToFile output, and add an option not to truncate the file.
* Change the parameters of FastMM_LogStateToFile from string to PWideChar to allow the calling code to avoid allocating strings (which may add clutter to the report). Reorder the parameters so that the order is more logical.
* Add support to FastMM_LogStateToFile for logging a differential state between two allocation group ranges.
* Include the relative allocation time when logging memory block details.
* Report thread IDs in decimal (was previously hexadecimal).
* Change allocation timestamps in crash logs to absolute times
* Include milliseconds in block logging timestamps
* Add FastMM_GetMemoryManagerState and FastMM_GetMemoryMap calls for backward compatibility with FastMM4
* Port the usage tracker demo to FastMM5
* Fix to large block thread contention handling: Previously large block thread contentions were not logged, and the thread would also not yield to other threads as intended.
* Add support for changing the virtual method table offsets used to correctly identify objects in e.g. leak reports. This is useful when compiling a borlndmm.dll that will be used with an application that was compiled with a different version of Delphi where the VMT offsets differ.
* Use the $90909090 debug fill pattern for allocated debug blocks in order to differentiate between errors involving uninitialized allocated memory and errors involving freed memory. Previously allocated debug blocks were initialized with the same $80808080 pattern as freed debug blocks.
* Add FastMM_BeginEraseAllocatedBlockContent and FastMM_EndEraseAllocatedBlockContent. When enabled this will fill newly allocated blocks with the debug pattern, helping to catch bugs involving the use of uninitialized memory. This is a subset of the debug mode functionality, at a substantially reduced CPU cost.
* Add a sanity check on the class name pointer in FastMM_DetectClassInstance as an additional safety net in order to prevent blocks from being misidentified as class instances in leak and state reports
* Fix the failure to correctly report class names in leak reports, etc. when the class name pointer is not aligned to SizeOf(Pointer).
* Add FastMM_DebugBreakAllocationNumber: Allows triggering of a break point in the debugger if the block with the specified allocation number is allocated.

##### Version 5.07
* Enhanced the debug support DLL (FastMM_FullDebugMode.dll) so that it will invalidate the stack trace memory map whenever a DLL is loaded or unloaded. This will reduce the number of (handled) exceptions when performing stack traces.
* Add thread safety to the event log writer, so simultaneous errors from multiple threads will be logged correctly.
* Fix a critical bug in the AllocMem handler that could cause it to not zero-initialize blocks close to the size limit of medium blocks while debug mode (FastMM_EnterDebugMode) is enabled.
* Fix many other minor issues reported by users or found via AI code analysis.

##### Version 5.08
* Add small block arena affinity:  With the mmosOptimizeForSpeed optimization strategy every thread is assigned a small block arena on its first small block allocation (the arena with the fewest live threads at the time), and allocates its small blocks there.  This significantly reduces cache thrashing around the first small block arena in multithreaded applications, at the cost of slightly increased fragmentation.  The other optimization strategies, and debug mode, keep the previous behaviour.
* Change the default optimization strategy from mmosBalanced to mmosOptimizeForSpeed, and increase the default number of small block arenas from 4 to 8.
* Add FastMM_SetSmallBlockArenaCount and FastMM_GetSmallBlockArenaCount, so that the number of small block arenas may be changed at runtime (up to CFastMM_MaxSmallBlockArenaCount).
* Add support for Windows on ARM (Arm64EC).  The debug support library for Arm64EC is named FastMM_FullDebugModeArm64EC.dll.  Since the JCL does not support Arm64EC yet, it describes return addresses by module and offset only.
* Add FastMM_GetDebugModeOptions and FastMM_SetDebugModeOptions, which control whether free medium blocks are merged and empty small block spans are freed in debug mode.  If an application runs out of address space in debug mode, removing the dmoNeverMergeFreeMediumBlocks option (and if that is not sufficient, dmoNeverFreeSmallBlockSpans as well) reduces memory usage.
* Callers can now tell when blocks were skipped due to a lock timeout:  FastMM_GetMemoryManagerState and FastMM_GetMemoryMap return whether all blocks were walked, FastMM_GetHeapStatus and FastMM_GetUsageSummary have overloads that return it, and FastMM_LogStateToFile and the memory leak check on shutdown report it.  The lock timeout of FastMM_WalkBlocks is now the total time that a walk waits for locks, so threads that never release their locks can no longer make the leak check on shutdown wait the timeout once for every span.
* Version 1.74 of the debug support library (FastMM_FullDebugMode.dll) produces more accurate stack traces:  32-bit raw stack traces only report the return addresses of the current call chain (they used to report everything on the stack that looked like a return address), and 64-bit stack traces are always frame based (raw stack traces left out system libraries and modules loaded above 4GB).  Stack traces are now converted to Unicode text (via the new LogStackTraceW), so source file and module names with characters outside the system code page are no longer lost.  With EurekaLog 7, routines in Windows and other DLLs are now named, and return addresses that EurekaLog cannot describe are described by module and offset instead of being left out (thanks to Ian Branch).
* Fix FastMM_ScanDebugBlocksForCorruption not detecting corruption of small debug blocks.
* The memory leak check on shutdown no longer fails on a leaked debug block whose header was overwritten (by an underrun of the block, for example):  The block is reported without its debug information, instead of the check failing with an invalid pointer error and the leak report being lost.
* Freeing a block a second time while it is still at the head of the pending free list is now rejected with an invalid pointer error, instead of corrupting the pending free list.
* In debug mode a freed medium block is now merged with a free neighbour that never held debug information (such as a fragment that is too small to be binned), so that such fragments are no longer wasted.
* ReallocMem now respects FastMM_BeginEraseAllocatedBlockContent and FastMM_BeginEraseFreedBlockContent when it has to move the block.
* If FastMM_FullDebugMode is defined then FastMM now starts in debug mode even if the debug support library is loaded dynamically and is not available (without stack traces), as documented.  The defines that configure event reporting (e.g. FastMM_NoMessageBoxes) now also apply to errors during installation, and with FastMM_NoMessageBoxes defined ReportMemoryLeaksOnShutdown = True no longer shows the leak summary in a message box on shutdown.
* Critical startup errors are now also displayed for service applications.
* Fix FastMM_GetMemoryMap not populating the memory map correctly, and FastMM_GetMemoryManagerState counting free small blocks as allocated and, after FastMM_EnterMinimumAddressAlignment, counting small blocks under the next larger size class.
* The 32-bit assembly language AllocMem and ReallocMem now raise EOutOfMemory for a negative size, like the other code paths.  (Thanks to Maxim Masiutin.)
* BorlndMM.dll now exports FastMM_ProcessAllPendingFrees, and its GetHeapStatus export no longer takes a timeout parameter (for backward compatibility).
* Add two optional profiling add-ons in the Profiling folder (see Profiling Tools above):  FastMM_SamplingProfiler, which records the memory manager state over time in a CSV file, and FastMM_SnapshotDiff, which compares two snapshots of the live allocations.  (Thanks to TetzkatLipHoka.)
* Add a test suite in the Tests folder (see Tests above).  (Thanks to TetzkatLipHoka.)
* Fix several issues in the Usage Tracker demo, mostly under 64-bit and with more than 2GB of memory.
* Fix several race conditions in FastMM_WalkBlocks and FastMM_ScanDebugBlocksForCorruption, and many other minor issues reported by users (thanks to Ian Branch, Jan Ryšavý and others) or found via AI code analysis.