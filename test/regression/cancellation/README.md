# Cooperative cancellation and bounded previews

Tests cancellation of synchronization, compaction, restoration and repair at
library checkpoints. Verifies byte-for-byte preservation of the archive and of
an existing file whose restore is interrupted. Also verifies progress values,
preview size limits and integrity after cancellation.

```sh
instantfpc ./.github/workflows/regression.pas --only=cancellation/
```

Cancellation is not an undo operation for restoration: entries already restored
or deleted remain changed. The current regular file is staged in a temporary
file and is not replaced until its copy and checksum validation finish.
Directory scanning and archive-header parsing finish before cancellation is
checked; final metadata application and archive replacement are not interrupted.
Progress describes the current phase, not an estimated overall completion time.
