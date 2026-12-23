# AGENTS.md

## Style guidelines

- Please always run the Air formatter after creating or editing R, Rmd or Quarto files.
- If `air` is not on the PATH, check for the VS Code extension's bundled executable at `~/.vscode/extensions/posit.air-vscode-*/bundled/bin/air`.

## Documentation

- Document each function, also internal functions. Add documentation to those internal functions previously without documentation when you edit them.

## Tests

- Put tests only in the corresponding test files (one source file corresponds to one test file), and don't just start new test files without corresponding source files.

## Review guidelines

Use Posit's [critical-code-reviewer skill](https://github.com/posit-dev/skills/blob/main/posit-dev/critical-code-reviewer/SKILL.md) for code reviews, together with the repository-specific guidance below.

### What to ignore

- Just ignore large snapshot file differences (these would just take up many tokens without delivering value)
- Ignore any graphic files.
- Ignore any small formatting issues.
- Ignore anything that is already found by GitHub action checks (spelling, indentation issues, etc.)

### What to focus on

- Focus on checking that the calculation logic and flow is correct.
- Focus on the coherence of the described user interface from documentation of functions and vignettes with actual code.
- Make sure that every newly added function has a roxygen2 documentation header, also internal functions.
- Focus on making sure that we don't have any dead code or any duplicate code. We want to keep the code base DRY (don't repeat yourself).
