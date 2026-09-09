# Repository Guide

## Architecture

* `PacletInfo.wl`: paclet metadata.
* `Kernel/`: core code; one file per feature in `Kernel/BlueArXiv/`.
* `Utility/`: auxiliary contexts for paclet path and sample data helper.
* `AutoCompletionData/`: front-end auto-completion.
* `Source/`: stable sample data.
* `Script/`: maintenance scripts.
* `build/`: generated paclet artifacts; avoid editing.

## Ownership Boundary

* Human-only:
    * `Workbench/`.
    * `TestSource/` and `Test/`: source and generated test.
    * `ResourceDefinition.nb`: CI/CD.
    * `Documentation/English/`: front-end documentation.
* AI-only:
    * `Sandbox/`: scratch, exploratory, test, etc.

## Runtime Context

* `` Yurie`BlueArXiv` ``: public APIs.
* `` Yurie`BlueArXiv`Sample` ``: sample data helpers.

## Notice

* Match existing Wolfram formatting; public symbols use lower camel case.
* arXiv and INSPIRE checks are network-dependent.

## Convention

* Naming
    * Prefer singular forms for section headings, file and directory names.

* Chat output
    * Surround display math blocks with blank lines for rendering compatibility.

* LaTeX
    * Prefer `pdfLaTeX` with `-synctex=1 -output-directory=.aux`.

* Python
    * Use `uv` for dependencies and `uv run <command>` for execution.

* Wolfram
    * Prefer file-based execution with `WolframKernel -script <file.wl>`.

* Lean
    * Manage toolchains with `elan`.
