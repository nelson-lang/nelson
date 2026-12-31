# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## 2.1.0 - UNRELEASED

### Added

- `f2c`: new `options` argument to pass f2c command line options.
- `lsim`: new `'zoh'` and `'foh'` input interpolation methods, chosen automatically by default.

### Changed

- The `slicot` module is now an external module: install it with `nmm('install', 'slicot')`.
- `control_system` no longer depends on SLICOT: `care`, `dare` and `bdschur` use new built-in solvers.
- `f2c` now runs inside Nelson as a builtin.
- `step` returns one response per input for multi-input models.

### Fixed

- `care` and `dare` take the descriptor matrix `E` into account.
- `lqr` uses the descriptor matrix of the model and returns `S = E' * X * E`.
- `bdschur` gives correct results for input matrices not in Schur form, and uses the `condmax` argument.
- `damp` sorts poles by natural frequency.
- `hsvd` returns values in decreasing order.
- `tf2ss` accepts a numerator shorter than the denominator.


## 2.0.0 - (2026-12-28)

Nelson 2.0 is a major release with improvements to the language, execution performance, scientific computing, and user interfaces.

This release introduces object-oriented programming, packages, a bytecode engine, and a web version of Nelson. It also introduces NFlow, a block diagram editor for modeling, simulation, and code generation.

### Added

#### Language

- Bytecode engine: faster execution of loops and recursive functions without changes to existing scripts.
- Object-oriented programming with `classdef`: value and handle classes, inheritance, enumerations, events and listeners, property validation, custom indexing, and save and load support.
- Packages and the `import` statement.
- Nested functions and local functions in scripts.
- `arguments` blocks for input validation.
- Direct indexing of function results, such as `f().Field` and `f()(1)`.

#### Environment

- `license` supports the `'test'` and `'checkout'` options.
- `savepath` saves the search path for future sessions, and `pathdef` returns the saved search path.

#### NFlow (1.0.0-beta.1)

- Block diagram editor for continuous, discrete, and physical systems (electrical, mechanical, and thermal).
- Simulation from the editor or from scripts using `sim`, `linmod`, and `trim`.
- Fixed-step and adaptive solvers.
- Code generation for the `ode2`, `ode3`, `ode5`, `ode8`, `ode1be`, and `ode23` solvers, including simulation steps.
- C and Rust code generation.
- FMI 2.0, FMI 3.0, and SSP import and export.
- FMI 2.0 and FMI 3.0 example FMUs include Windows ARM64 libraries.
- The `nflow-3` model file format is frozen for this release.

#### Web (preview)

- Web desktop with a Command Window, editor, workspace, and figures.
- The web desktop is available in a browser or through the `nelson-webview` application.
- WebAssembly build: Nelson runs directly in a browser without installation or a server.

#### Desktop and interactive tools

- Integrated debugger on both Qt and web desktops, with breakpoints, step-by-step execution, and variable inspection.
- Notebooks (`.nlx`) combining code, results, and text.
- Gallery of animated demos.
- Documentation window.
- `more` displays long output one page at a time in the terminal.

#### Data analysis

- `datetime`, `duration`, and `calendarDuration`, with time zone support and calendar arithmetic.
- `table`, `timetable`, and `timeseries`, with joins, grouping, and missing data handling.
- `categorical` arrays.
- `containers.Map`.
- Statistics: distribution fitting, regression, hypothesis testing, clustering, and classification.
- 2-D and 3-D image processing.

#### Scientific computing

- `qz`, `ordqz`, `ordschur`, and `ordeig` compute and reorder Schur and generalized Schur decompositions.
- `decomposition` factorizes a matrix once to solve several linear systems.
- `dmperm` returns the Dulmage-Mendelsohn decomposition of a matrix.
- `eigs` and `svds` compute a few eigenvalues or singular values of sparse and full matrices.
- `zpk` models, with several inputs and outputs, and `zpkdata`.
- `dss`, `order`, `isproper`, `nmodels`, `isstable`, and `conj` for dynamic system models.
- Internal time delays in `ss` models, for example in a feedback loop with a delay, with `hasdelay`, `hasInternalDelay`, `totaldelay`, `absorbDelay`, `pade`, `getDelayModel`, and `setDelayModel`.
- Arrays of dynamic system models, with `stack` and `repsys`.
- `allmargin`, the `foh`, `impulse`, `matched`, and `least-squares` methods of `c2d` with `c2dOptions`, and the `foh` and `matched` methods of `d2c`.
- `frd` models made of frequency response data, with `frdata`, `interp`, `fselect`, `fdel`, `fcat`, `fnorm`, and `chgFreqUnit`.
- `rss` and `drss` create random stable models.
- Ordinary differential equation solvers, including `ode45` and `ode15s`.
- Delay differential equation solver (`dde23`).
- Boundary value problem solver (`bvp4c`).
- Optimization functions: `fminsearch`, `fmincon`, `fsolve`, `linprog`, and `quadprog`.
- Problem-based optimization.
- Optional GPU computing with `gpuArray` on Windows, Linux, and macOS, without requiring a proprietary GPU computing stack.
- WebGPU support for `gpuArray`, including:
  - GPU execution of functions using `arrayfun`.
  - Custom WGSL kernels with `parallel.gpu.WGSLKernel`.
  - Mixed-radix FFT.
  - Page-wise operations with `pagefun`.
  - Sparse matrix operations: multiplication, addition, block operations, indexing, and concatenation.
  - Sparse matrix creation using the `'like'` option.
  - GPU iterative solvers: `pcg`, `bicgstab`, `cgs`, `bicg`, `qmr`, `gmres`, `minres`, `lsqr`, and `lsmr`.

#### Graphics and user interfaces

- Pie, donut, bubble, polar, and box charts, and `heatmap`.
- `isosurface`, annotations, and lighting.
- `uifigure` components: panels, tabs, grid layouts, sliders, gauges, tables, and trees.
- `getpixelposition` and `setpixelposition` to get and set the position of figures, containers, controls, and axes in pixels, regardless of their `Units` property.

#### Interoperability

- Reading and writing `.xlsx` files on all platforms.
- Optional NetCDF and Parquet support.
- `readlines` and `writelines`.
- Partial loading and saving of MAT-files using `matfile`.
- Archive and compression support through `nelson.io.zip`, `nelson.io.zstd`, `nelson.io.gzip`, and `nelson.io.tar`:
  - Reading and writing ZIP and TAR archives.
  - Support for Gzip and Zstandard compression.
  - Direct access to archive entries and compressed data without extracting files.
  - File identifiers with `fopen` for archive entries and compressed data.
  - Password-protected ZIP archives with WinZip AES and traditional encryption.
  - HTTP and HTTPS sources.
- Python package to control Nelson from Python, with NumPy and pandas data conversion.
- `nelson.os.Process` to run external programs with non-blocking standard input and output.
- Optional `compiler` module to build standalone applications and installers from `.m` files.

#### Artificial Intelligence

- AI tools available under the `nelson.ai` namespace:
  - `nelson.ai.ask`, `nelson.ai.options`, and `nelson.ai.models`: support for Ollama, OpenAI-compatible APIs, and Codex CLI.
  - `nelson.ai.agent`: agent execution loop.
  - `nelson.ai.skills`: skill management.
  - `nelson.ai.mcp.server`, `nelson.ai.mcp.info`, and `nelson.ai.mcp.call`: Model Context Protocol (MCP) server and in-process tools.
  - `nelson.ai.acp.connect`, `nelson.ai.acp.prompt`, and `nelson.ai.acp.close`: Agent Client Protocol (ACP) client using `nelson.os.Process`.

#### Developer tools

- Static code analysis with `checkcode` and `nelson-lint`.
- Language Server Protocol (LSP) support with `nelson-lsp`.
- Test reports with `nelson.unittest` in HTML, JSON, JUnit XML, and TAP13 formats.
- `nmm`: dependency resolution, lockfiles, and package publishing.

### Changed

#### Breaking changes

- The `end` keyword is required to close blocks.
- A function file must have the same name as its main function. A mismatch now raises an error.
- `isapprox` now performs element-wise comparisons and accepts a tolerance level or the `AbsoluteTolerance` and `RelativeTolerance` options. The previous behavior is available through `isapproxnorm`.
- Deleting elements by assignment depends on what is written on the right side:
  - `A(i) = []` deletes. An empty variable (`e = []; A(i) = e`) raises an error instead. This applies to all array types, including `table`, `dictionary`, `categorical`, and `gpuArray`.
  - `A(i) = []` also works on `tf` and `ss` models, and on `MException` arrays.
  - `A(i) = ''` also deletes in numeric, cell, structure, object, `MException`, and `gpuArray` arrays. Elsewhere `''` is a value: `""` in a string array, `NaN` in a `duration` array, an error for a table variable or a numeric `dictionary`.
- `tf` and `ss` models:
  - Channel and state names and units are a column with one text per channel, empty when not set. `Notes`, `InputGroup`, `OutputGroup`, and delays have a fixed type and size.
  - Combining models keeps a name, unit, or group only when both models agree. `UserData` and `Name` are no longer copied, and different time units raise an error.
  - `tfdata` returns cell arrays. `tfdata(sys, 'v')` returns vectors for a model with one input and one output.
  - Time delays are used by `evalfr`, `freqresp`, and the display, which has a new layout.
  - `tf` coefficients of different lengths are completed at the end when the variable is `z^-1` or `q^-1`.
  - `c2d` and `d2c` scale the states differently with the `tustin` and `prewarp` methods. The response of the model is the same.
  - The discrete-time `impulse` response is divided by the sample time.
  - `bode` and `bodeplot` return the gain as an absolute value instead of decibels.
  - `size(sys, 3)` is a number of models. Use `order` to get the number of states of an `ss` model.
- A character assigned to a numeric `dictionary` is stored as its code: `d(key) = '5'` stores 53, `d(key) = "5"` stores 5.

#### Language

- A function file on the path always takes precedence over a built-in function with the same name.
- A variable cleared after a `global` declaration is local again: the next assignment no longer changes the global variable.
- `clear` accepts wildcards and package functions (`clear +pkg/name`), and ignores a name that matches nothing.
- A function file with a syntax error raises an error only when the function is called.
- `{` and `[` followed only by new lines before the closing bracket give an empty cell or matrix.
- `A(i, []) = B` with an empty variable `B` leaves `A` unchanged instead of raising an error. `A(i, []) = []` still raises an error.
- `clear global` also removes the link of the current workspace: the next assignment creates a local variable.
- `isglobal` returns true only for a variable declared global in the current workspace.
- `ismethod` supports the classes defined by an `@class` folder and returns `false` for values without methods.
- Single quotes group the text of a command argument: `cd 'my folder'` works. An unterminated quote raises an error.
- `subsasgn` accepts several indexing steps, as in `subsasgn(A, substruct('.', 'x', '()', {2}), 5)`.
- `T.Var = value` accepts a value with another number of columns than the existing table variable.

#### Environment

- `system` displays the command output when at most one output is requested.
- `diary(filename)` starts recording and no longer deletes an existing file.
- On Windows, `which` returns paths with the `\` separator.
- `exist` finds a file on the path when its extension is given, as in `exist('cos.m')`, and returns 7 for a directory with the `'file'` category.

#### Performance and numerical computing

- Improved performance of linear algebra operations (`\`, `/`, `lu`, `det`, and `chol`).
- More consistent handling of `NaN`, `Inf`, and edge cases in linear algebra operations.
- Consistent results across platforms for small matrices.
- Added the `'like'` option to existing functions, including `eps`, `realmax`, and `intmax`.
- `interp1` supports unsorted sample points.
- `ishermitian` supports real and complex sparse matrices.
- `issymmetric` supports sparse matrices. The tolerance-based syntax `issymmetric(A, tol)` checks the difference between `A(i, j)` and `A(j, i)` in both directions.
- `eig` with one output returns the correct eigenvalues of complex Hermitian matrices.
- `rand` accepts the older `'state'`, `'seed'`, and `'twister'` syntaxes, and `randn` the `'state'` and `'seed'` ones, to set, read, and restore the generator state. They use the older generators, and `rand` and `randn` then have separate states until `rng('default')` or `rng(seed, generator)` is called.
- `rem` and `mod` accept sparse arrays.
- `^` and `.^` accept a sparse exponent with a full base and return a full result. A negative sparse base with a non-integer exponent gives a complex result instead of `NaN`.
- `isequal`, `isequaln`, and `isequalto` ignore the zeros stored in sparse matrices.

#### File management

- Added support for `save -struct`.
- `filewrite` is approximately 6 times faster when writing large text files.
- `sscanf` and `fscanf` stop at the first item that does not match the format: `sscanf('1.2.3', '%d.%d')` returns `[1; 2]`.
- On Windows, `mfilename` and `nfilename` return full paths with the `\` separator, as returned by `filesep`.
- `load` reads sparse matrices saved with more allocated elements than stored elements.

#### MEX files

- Fixed sparse matrices passed to MEX functions: `mxGetJc` now includes its last element (the number of nonzero elements), and a returned sparse matrix with fewer elements than its `nzmax` keeps its values. The zeros stored in a returned sparse matrix are kept.
- `mex` supports `-L`, `-outdir`, `-largeArrayDims`, and `-lmwblas` (BLAS library of Nelson, declared in `blas.h`). `CFLAGS=` no longer raises an error.
- `mex.h` includes `stdio.h` and `stdlib.h`.
- `mxGetN` returns the product of all dimensions after the first one, `mxGetClassName` returns `double` or `logical` for sparse matrices, `mxIsClass` recognizes function handles, and `mxGetElementSize` counts both parts of interleaved complex values.
- MEX functions built with `-R2018a` receive full complex arrays with interleaved values, and `mxGetPr` works on real arrays.
- `mxGetField` and `mxGetFieldByNumber` return the stored value instead of a copy: changes made in place are kept. They return `NULL` for a field that was never set, including in elements added by an assignment such as `s(3).y = 2`.
- `mxGetProperty` and `mxSetProperty` support Nelson objects, such as the `identifier` of an `MException`.
- Function handles, `datetime`, `MException`, and other objects are no longer seen as structures (except objects of old-style classes, which have fields): `mxGetClassID` returns `mxFUNCTION_CLASS`, `mxOBJECT_CLASS`, or `mxOPAQUE_CLASS`.
- An error in the function called by `mexCallMATLAB` stops the MEX function and keeps its identifier. After `mexSetTrapFlag(1)`, `mexCallMATLAB` returns 1 instead.
- `mexGetVariable`, `mexGetVariablePtr`, and `mexPutVariable` use the workspace of the calling function for `caller`, and support global variables.
- Added `mat.h` to read and write `.mat` files from MEX functions (`matOpen`, `matGetVariable`, `matPutVariable`, and others).
- Added `lapack.h` and `-lmwlapack` to call more than 900 LAPACK functions with 64-bit integers.
- Added `mexSetTrapFlag`, `mexGet`, `mexSet`, `mexIsGlobal`, `mxIsFromGlobalWS`, `mxCreateSharedDataCopy`, `mxUnshareArray`, and other older functions.
- An error in the code run by `mexEvalString` is displayed and makes it return 1 instead of stopping the MEX function.

#### Graphics and user interfaces

- `plot`, `surf`, `patch`, and `text` support `hgtransform` objects as parents.
- `patch` no longer changes manually defined axes limits (`XLim`, `YLim`, and `ZLim`).
- `xlim`, `ylim`, and `zlim` accept and return `datetime` limits on datetime axes.
- `image`, `imagesc`, and `imshow` set manual axes limits to the image boundaries and leave axes unchanged when `hold` is enabled.
- The `'characters'` unit for figures, axes, and UI components now uses a 7 by 15 point cell.
- `Position`, `InnerPosition`, and `OuterPosition` properties of figures, axes, charts, layouts, legends, colorbars, `uicontrol`, and UI components require four finite numeric values with non-negative width and height. The same validation applies to the `Position` property of `rectangle`.
- `line` and `hggroup` no longer create an axes in the current figure when a parent is explicitly specified.
- `drawnow`, `pause`, `figure`, `waitfor`, and the command prompt now process all pending graphics and timer callbacks instead of one callback per call.

### Deprecated

- The Qt desktop, the `qml_engine` module, and all Qt dependencies will be removed in Nelson 2.1.0. The Qt desktop will be replaced by the webview-based desktop.

### Removed

- COM support on Windows (`com_engine` module, available as an external module). Excel files are now handled by the native `.xlsx` functions.
- Nelson in the cloud (`sio_client` module), replaced by the web desktop and the WebAssembly build.
- Gateway generator (`nig` module, replaced by the external module `ngen`).
- Chocolatey and Scoop packaging scripts have been moved to a separate repository.

### Acknowledgements

Special thanks to Serge Steer, Ramine Nikoukhah, Yann Debray, and Sylvain Corlay for their work and ideas, which have helped shape Nelson 2.0.0.

## Previous changelog

[Changelog v1.x.x](CHANGELOG-1.x.x.md)

[Changelog v0.7.x](CHANGELOG-0.7.x.md)

[Changelog v0.6.x](CHANGELOG-0.6.x.md)

[Changelog v0.5.x](CHANGELOG-0.5.x.md)

[Changelog v0.4.x](CHANGELOG-0.4.x.md)

[Changelog v0.3.x](CHANGELOG-0.3.x.md)

[Changelog v0.2.x](CHANGELOG-0.2.x.md)

[Changelog v0.1.x](CHANGELOG-0.1.x.md)
