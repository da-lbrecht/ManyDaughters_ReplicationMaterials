# Creating the Zenodo archive

This repository uses Git LFS for many data and document files. A normal Git
archive can contain LFS pointer text instead of the actual file contents.
`build_zenodo_archive.py` creates a ZIP from the committed Git revision while
replacing every LFS pointer with its corresponding local LFS object.

The generated ZIP is a publication artifact for upload to Zenodo. It is ignored
by Git and must not be pushed to GitHub.

## Prerequisites

- Git and Git LFS
- Python 3
- Enough free disk space for the archive and its temporary `.zip.part` file
- A clean, committed repository state representing the version to publish

Run all commands below from the repository root.

## Update and prepare the repository

1. Make and review the desired changes to the replication materials.
2. Commit those changes. The builder packages the current `HEAD`, not untracked
   or uncommitted working-tree files.
3. Fetch the LFS objects required by the current `main` revision:

   ```powershell
   git lfs fetch origin main
   ```

4. Confirm the intended commit and repository status:

   ```powershell
   git rev-parse HEAD
   git status --short --branch
   ```

## Build the archive

The builder deliberately refuses to overwrite an existing complete or partial
archive. Rename or remove an earlier local archive before starting a new build.

```powershell
python .\build_zenodo_archive.py
```

The script:

- reads the committed files at `HEAD` directly from Git;
- substitutes actual contents from `.git/lfs/objects` for LFS pointers;
- checks each LFS object's size against its pointer metadata;
- writes `ManyDaughters_ReplicationMaterials_zenodo.zip.part` during the build;
- logs progress, processing rate, and ETA to `zenodo-archive-progress.log`;
- reopens the finished ZIP and verifies its entry count; and
- only then renames the partial file to
  `ManyDaughters_ReplicationMaterials_zenodo.zip`.

The archive excludes `.git`, untracked files, runtime logs, and temporary local
folders because it is generated exclusively from the committed Git index.

To monitor a build from a second PowerShell window:

```powershell
Get-Content .\zenodo-archive-progress.log -Wait -Tail 5
```

A successful run ends with a `COMPLETE` line. A failed run ends with `FAILED`
and keeps the `.zip.part` file for diagnosis; it is not a valid final archive.

## Verify and publish

Test the ZIP structure and calculate a checksum:

```powershell
python -m zipfile -t .\ManyDaughters_ReplicationMaterials_zenodo.zip
Get-FileHash .\ManyDaughters_ReplicationMaterials_zenodo.zip -Algorithm SHA256
```

Upload the ZIP to the appropriate Zenodo record and record the published version,
Git commit hash, and SHA-256 checksum in the release notes. Do not run `git add`
with the ZIP; `.gitignore` excludes it intentionally.

Finally, push the committed source changes, the builder, and this documentation
to GitHub in the normal way. The ZIP itself belongs on Zenodo.

## Files created during an archive run

| Path | Purpose | Keep? |
| --- | --- | --- |
| `build_zenodo_archive.py` | Reproducible archive builder | Yes; commit to Git |
| `ZENODO_WORKFLOW.md` | This workflow | Yes; commit to Git |
| `ManyDaughters_ReplicationMaterials_zenodo.zip` | Final Zenodo upload | Keep locally/upload to Zenodo; do not commit |
| `*.zip.part` | Incomplete build output | Remove after diagnosing a failed/interrupted run |
| `zenodo-archive-*.log` | Local progress/diagnostic logs | Optional; do not commit |
| `_zenodo_clone/` | Superseded temporary clone from the old workflow | No |
