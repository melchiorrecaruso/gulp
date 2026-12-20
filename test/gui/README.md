# GUI regression test

Requires Lazarus, LCL and LazControls, like `gulpux`. This test is separate from
the plain-FPC regression suite because it creates the real application form
and runs its event handlers and worker threads.

From the repository root:

```sh
lazbuild test/gui/gui_regression.lpi
build/bin/gui-regression
```

On a headless Linux machine, install Xvfb and run:

```sh
timeout 60s xvfb-run -a build/bin/gui-regression
```

The program creates a new temporary directory, prints its path and leaves its
fixtures there for inspection. It uses the test executable's own application
configuration file, not gulpux's settings. Exit status zero means success.

Coverage:

- synchronization followed by automatic listing;
- close veto and disabled navigation while a worker is running;
- completion restores navigation and hides progress;
- historical file previews and live search event wiring;
- deletion-only revisions, including an empty final snapshot;
- restore of a selected revision into an existing destination;
- non-deleting restore preserves unrelated destination files;
- restore completion and failure return to the original working directory;
- worker exceptions appear in the log and leave usable navigation;
- cooperative cancellation, including cancellation before the worker starts;
- numeric ascending/descending column sorting and phase progress;
- selective restoration of a single file;
- normalized absolute/relative sync paths, rejected parent escapes and invalid patterns;
- text/binary preview classification;
- a cancelled preview keeps the archive open in the browser;
- sync messages stay in the log, sync warnings (unreadable file, Unix non-root
  only) open the log page, and the working directory is restored after a sync;
- context-menu sorting and its checked state;
- More menu: check and purge of the open archive, purge confirmation (declined
  purge leaves the archive unchanged), reopening afterwards, operation log page;
- closing during an operation asks for confirmation; declining keeps it running.

Confirmations go through `GulpMain.ConfirmAction`, which the test replaces with
an automatic answer. The native dialogs and validation messages
(`ShowMessage`) are not automated. Manually verify these additional cases with
disposable files/directories:

1. Select a sync root, then remove it before confirming: an error is displayed,
   no worker starts, and no archive is created or changed.
2. Leave the restore destination empty or select a missing directory: no restore
   starts, and the configuration screen remains available.
3. During a long operation, press Cancel: the request is handled at a safe
   checkpoint. Scanning a directory or parsing headers can delay cancellation.
   The current phase's percentage is not an overall completion estimate.
4. Choose the deleting restore mode: confirmation defaults to No. Canceling
   leaves the destination untouched; confirming applies the selected snapshot
   and removes unrelated files. Never test this on valuable data.
5. Purge or repair an archive (welcome page or More menu): confirmation
   defaults to No. Close the window during a long operation and confirm: the
   operation is cancelled and the window closes once the worker stops.
6. Open About from the More menu: the version matches `gulp --version` and the
   website link opens in the browser.

Some GTK2/LCL installations emit GObject/pixbuf diagnostics while rendering
list-view icons under Xvfb. These diagnostics should be investigated separately
from the test's functional assertions; they are not suppressed by the test.
