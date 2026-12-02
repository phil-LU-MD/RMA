# UNGA project conventions

## Folders

- `import/` — inputs: downloaded data and anything cached from a remote source
  (vote data, UN Digital Library lookups, Comtrade extracts).
- `export/` — outputs: figures, tables, and any other generated artifact.

Scripts should write inputs to `import/` and outputs to `export/`. Use this
lowercase spelling throughout, including in comments and documentation.
