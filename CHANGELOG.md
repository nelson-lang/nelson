# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## 2.1.0 - (UNRELEASED)

### Added

#### Graphics and user interfaces

- Interactive figures: zoom, pan, rotate (with `RotateStyle` `'box'`), data tips, brushing and plot editing from the figure toolbar, the axes toolbar, the default menus, context menus, keyboard shortcuts and touch, with a live preview while dragging.
- Figure menu bar: with `MenuBar` `'figure'` a figure window shows the menus File, Edit, View, Insert, Tools and Help above its toolbar, before the menus added with `uimenu`. A figure window shows them in the menu bar of the system on macOS and in its own native menu bar on Windows, light or dark as the theme; on Linux, and for a figure docked in the desktop or shown in a notebook, the page of the figure draws the bar.
- Desktop and NFlow menus on Windows: the desktop window and the NFlow editor window show their menus in a native menu bar, light or dark as the theme, as they already do in the menu bar of the system on macOS. The NFlow window then has no title bar row in its page: the title of the window gives the name of the model.
- Default figure menus: the Ctrl+key accelerators (Cmd+key on macOS) of Open, Close, Save, Print, Undo, Redo, Cut, Copy, Paste and Select All show in the menus and run; Edit gains Cut, Copy, Paste, Delete and Select All for the plot edit mode, Insert gains Z Label and Light, and the Insert items that need an axes are disabled without one.
- Figure toolbar: `ToolBar` `'auto'` follows `MenuBar`, so a figure created with `MenuBar` `'none'` has neither bar, and `ToolBar` `'figure'` shows the toolbar alone. When the menu bar or the toolbar appears or goes, the window grows or shrinks at its top: the drawing area stays where `Position` says.
- Data tips: `datatip`, `datacursormode` and `dataTipTextRow`, with templates, `UpdateFcn`, `DisplayStyle`, `SnapToDataVertex`, pinned and draggable tips.
- Brushing and linking: `brush` (`BrushData`, 3-D data, removal, copy and export of brushed data), `linkdata`, `refreshdata`, `linkaxes` and `linkprop`.
- Axes interactions: `axtoolbarbtn`, `addToolbarExplorationButtons`, `removeToolbarExplorationButtons`, `enableLegacyExplorationModes`, `panInteraction`, `zoomInteraction`, `regionZoomInteraction`, `rotateInteraction`, `rulerPanInteraction`, `dataTipInteraction`, `editInteraction` and `scroll`.
- `plotedit`: select, move, resize, copy, cut, paste and delete (with undo) axes, annotations and texts; `hittest`.
- Waiting for the user: `uiwait`, `uiresume`, `ginput`, `rbbox`, `dragrect`, `gtext` and `menu`.
- `uitoolbar`, `uipushtool`, `uitoggletool`, `cameratoolbar`, `uiimage`, `uihyperlink` and `uicolorpicker`; `Pointer` shapes drawn as high-resolution cursors on every platform; `ValueChangingFcn` of sliders and knobs.
- Plots: `pie3`, `plotyy`, `polar`, `rose`, `ezplot`, `trimesh`, `tetramesh`, `xregion`, `yregion`, `polarregion`, `thetaregion`, `radiusregion`, `xsecondarylabel`, `ysecondarylabel` and `zsecondarylabel`.
- Figure and axes tools: `alpha`, `alphamap`, `alim`, `fontsize`, `fontname`, `listfonts`, `movegui`, `align`, `uistack`, `orient`, `closereq`, `hidden`, `textwrap`, `texlabel`, `xscale`, `yscale`, `zscale`, `orderedcolors`, `linestyleorder`, `hex2rgb`, `rgb2hex`, `viewmtx`, `ruler2num`, `num2ruler`, `guidata`, `guihandles` and `ishghandle`.
- LaTeX math in texts, tick labels, legends and colorbars (fractions, delimiters, spacing), and TeX markup with fixed-width fonts.
- `exportgraphics` (PNG, JPEG, TIFF, GIF with `Append`, PDF, SVG, EPS and EMF), `hgsave` and `hgload`; `print` writes EPS (`-deps`, `-depsc`), EMF (`-dmeta`) and to the clipboard (`-clipboard`); PDF exports embed their fonts.
- `VideoWriter` and `VideoReader`: AVI (Motion JPEG, uncompressed, grayscale and indexed) and MPEG-4 H.264 (Media Foundation on Windows, OpenH264 on Linux and macOS when it is installed).
- `imtile`, `divergence` and `clipboard`.
- `openfig` opens `.fig` files stored as MAT-files (level 5) by other programs: figures, axes, lines, surfaces, patches, texts, images, bars and legends.

#### Developer tools

- `test_run` accepts a directory (or a cell of directories) as a target: every `test_*.m`, `bug_*.m` and, with the `all` or `benchs` option, `bench_*.m` file found directly in it is executed, without that directory being a registered module.
#### Graphs and networks

- New `graph_algorithms` module: `graph` and `digraph` objects with `Nodes` and `Edges` tables, editing (`addnode`, `addedge`, `rmnode`, `rmedge`, `reordernodes`, `subgraph`, `simplify`), structure (`degree`, `neighbors`, `predecessors`, `successors`, `inedges`, `outedges`, `findnode`, `findedge`, `edgecount`, `ismultigraph`), matrices (`adjacency`, `incidence`, `laplacian`), searches (`bfsearch`, `dfsearch`), paths (`shortestpath`, `shortestpathtree`, `distances`, `nearest`, `allpaths`), cycles (`hascycles`, `allcycles`, `cyclebasis`), connectivity (`conncomp`, `biconncomp`, `bctree`, `condensation`, `toposort`, `isdag`, `transclosure`, `transreduction`), `minspantree`, `maxflow`, `centrality`, `isomorphism` and `isisomorphic`.
- `plot` of a graph returns a `GraphPlot` object with the `auto`, `circle`, `force`, `force3`, `layered`, `subspace` and `subspace3` layouts, `layout`, `layoutcoords`, `highlight`, `labelnode` and `labeledge`.
- `gplot`, `treeplot`, `treelayout`, `etree`, `dmperm` and `matchpairs`.
- `WITH_GRAPH_ALGORITHMS_MODULE` and `NELSON_PORTABLE_WITH_GRAPH_ALGORITHMS` build options; the graph core library is built in every case.

#### Mathematics

- Linear algebra: `qz` (generalized Schur decomposition), `ordqz` and `ordschur` (reordering of a Schur form), `ordeig` (eigenvalues of a quasi-triangular form), `polyeig` (polynomial eigenvalue problems), `sylvester` (Sylvester equation), `funm` (matrix functions by the Schur-Parlett algorithm) and `expmv` (action of the matrix exponential on a vector, for full or sparse matrices and function handles).
- Special functions: `ellipke` (complete elliptic integrals) and `ellipj` (Jacobi elliptic functions).
- Sparse matrices: `amd` and `colamd` fill-reducing orderings.

#### Signal processing and control systems

- Spectra and filter design: `freqs` (analog frequency response), `firpm` (Parks-McClellan FIR design), `levinson` (Levinson-Durbin recursion), `lpc` (linear predictive coefficients) and `czt` (chirp z-transform).
- Cepstral analysis: `cceps` (complex cepstrum) and `rceps` (real cepstrum).
- Model conversions and helpers: `residuez` (z-domain partial fractions), `zp2ss`, `ss2zp`, `zplane` (pole-zero plot) and `cplxpair` (sort values into complex-conjugate pairs).
- Control systems: `nichols` (Nichols plot), `pade` (Pade time-delay approximation), `canon` (canonical state-space forms), `ss2ss` (state-coordinate transform), `modred` (model order reduction), `lqg` (linear-quadratic-Gaussian design) and `zpkdata` (zero-pole-gain data).

#### Interoperability

- HDF5: `h5info` returns the groups, datasets and attributes of an HDF5 file, and `h5disp` prints them, without loading the data.

#### Web

- WebAssembly build: `uigetfile`, `uiputfile` and `uigetdir` open a dialog on the virtual file system of the browser; `uigetfile` can also copy a file of the computer into it.

### Changed

- `nmm` loads installed packages after the packages they depend on, and `nmm graph` returns the dependency `digraph` when the `graph_algorithms` module is there.
- `categorical` names each distinct numeric value once: building a categorical array from a large numeric array is much faster.
- Desktop menus drawn by the page (Linux, web browser) have the entries of the native menu bar of macOS and Windows: each shortcut is shown, a recent file reads `Open` and its name with its path as tooltip, and a saved layout is removed with its own `Remove layout` entry.
- `fzero` from a start point looks for a sign change as the reference does (first step `x0/50`, growing by `sqrt(2)`, left point first), then takes the same Brent-Dekker steps: the same points are evaluated, `TolX` is `eps` by default and `MaxFunEvals` and `MaxIter` are not used. A failed search returns `NaN` with exit flag -3 (NaN or Inf value), -4 (complex value) or -6 (no sign change before infinity), a pole such as that of `1/x` gives -5, and `output` counts the search steps in `intervaliterations`.
- `fminbnd` takes the same golden section and parabolic steps as the reference: `MaxFunEvals` and `MaxIter` are tested after each step before convergence, a lower bound above the upper one returns `[]` with exit flag -2, and the output function receives the point just evaluated.
- `fzero` and `fminbnd`: `Display`, `OutputFcn` and extra arguments after the options follow the reference, and `FunValCheck` rejects NaN and complex values but accepts Inf.
- NFlow orders blocks, finds algebraic loops and groups mechanical islands with the shared graph core.
- The desktop, figures, editor and dialogs run in a webview window: Qt is no longer used.
- Internal built-ins and helper functions formerly named `__name__` are now in `nelson.<module>.internal` packages, for example `nelson.graphics.internal.quiver.
- Code run by `eval`, `evalin` and callbacks compiles about 10 times faster when it calls package functions such as `nelson.math.internal.flip`: their namespace is no longer looked up on disk.
- Figures are drawn by one renderer, on screen and in exports, with per-pixel translucency.
- `'characters'` units of the root, figures, axes and UI components use a 5.6 by 15 point cell (112/15 by 20 pixels).
- `piechart`, `donutchart` and `bubblecloud` take the place of the current axes (its subplot cell or its tile), accept a UI container or a tiled layout as parent, and refuse a held axes.
- `xline` and `yline` place their label beside the line, or on it with a gap in the line, from `LabelHorizontalAlignment` and `LabelVerticalAlignment`; `LabelColor` follows `Color` until it is set.
- `FaceAlpha` and `EdgeAlpha` of `patch` set to `'flat'` or `'interp'` read `FaceVertexAlphaData` through `AlphaDataMapping`, `ALim` and the alphamap.
- A `heatmap` with `ColorScaling` `'log'` labels its colorbar with powers of ten.
- Sliders and knobs of UI figures choose as many ticks as their labels leave room for.
- `contour` levels: `LevelListMode` or `LevelStepMode` set to `'auto'`, afterwards or with the levels, computes the levels again.
- `findobj` and `findall` list objects level by level, over all the handles given: each object comes before the children of the objects listed before it.
- `String` of a text, `Title` of a panel and `Label` of `xline` and `yline` read back a character matrix as given, a vector of numbers as a character matrix with one line per element, and a numeric matrix as no text.
- `ColumnWidth` of a `uitable` accepts `'auto'`, `'fit'`, a whole weight such as `'2x'`, or a cell row of these and of widths in pixels; other values are errors.
- `MaxRenderedResolution` of an image accepts `'none'` or a whole number of pixels.
- Table variable properties such as `ZVariable` or `SizeVariable` keep the value given: a name, an index, a cell or a string array; setting a value equal to the current one changes nothing. On a chart made from arrays, `XVariable`, `YVariable` and `ZVariable` are refused when the data of that axis were given (`XDataMode` `'manual'`).
- Images and surfaces compute their colors on several threads: updating a 2000 by 2000 `imagesc` takes 4 times less time.
- Setting `XData` or `YData` of a line with millions of points and reading its limits copy the data fewer times: 3 times faster.
- Data tips on a line with a million points are placed and moved without copying its data: 3 times faster.
- Panning and zooming a line with a million points and sorted `XData` no longer reads every point at each frame: about 70 frames per second.
- Creating a graphics object allocates less: a surface is created and deleted in about 290 µs instead of 450 µs, and its color image is computed at its first drawing only.
- Drawing a figure in a disconnected Windows session (`getframe`, `print`, `exportgraphics`) fails at once with its own error instead of waiting for the page; `test_run` reports such a test as skipped.
- After `axis equal` or `daspect`, zooming back out stops at the limits the data has with an automatic aspect ratio (`[0 10 0 10]` for `plot(0:10, 0:10)`), instead of the widened limits shown first.
- `'padded'` limits add 7 % of the data extent once: they no longer grew a second time when the axes were drawn again.
- With both the data and the plot box aspect ratios fixed, an axis whose data starts or ends at zero keeps 0 as its limit and its tick, instead of a rounding error such as -4.4e-16.
- A duration ruler with a one-unit format (`h`, `min`, ...) takes at most ten steps across its limits: 48 hours tick every 10 hours, not every 5.
- `heatmap` accepts `Units`, `Position`, `OuterPosition`, `InnerPosition` and `PositionConstraint` as name-value arguments; they failed with an error about the image.
- A ruler too short for four ticks (an axes about 65 pixels high or less, the z ruler of a view from or near the top) takes the automatic limits of the reference: two ticks at least, and three places at most for the ticks and the ends left off them. A view near the top takes them with or without a data aspect ratio.
- 'latex' interpreter: Latin italic letters side by side are set as a word, without an italic correction between them (`$HHH$`, `$ff$` were up to 50 pixels too wide at 40 points), and a control space `\ ` is about half an em wide.
- `uipanel` and `uibuttongroup`: the title band is drawn at the reference height (about 1.23 times the font size, taller than the band `InnerPosition` counts); in a figure it hides the top of the children, in a uifigure the children are drawn over it.
- `piechart` and `donutchart`: with `FontSizeMode` 'auto' the font shrinks with the chart as the font of an axes does (10 down to 8 points), and fractional sizes are drawn as such.
- Polar axes: a theta label stands a fifth of the font size out of the disc, plus up to 2 points between 8 and 10 points (5.3 pixels at 10 points instead of 6.5), and `TightInset` counts the same box; the title bottom stands 1.1 pixels plus 0.22 pixels per point above the highest label, or above the disc without labels.
- Polar axes: the outer circle is `ThetaColor` at `GridAlpha` laid over the ring on the limit, darker than the rings, instead of a ring of grid color.
- A polar axes given to `subplot` takes the automatic font of its grid cell (8.5 points in a 2-by-3 grid).
- The colorbar of a log color scale, and that of a `heatmap` with `ColorScaling` 'log', draw minor ticks at 2 to 9 times each power of ten.
- `polarplot`, `polarscatter`, `polarhistogram`, `polarbubblechart` and `compassplot` without `hold on` reset every property of the polar axes but its place, even before any data, and `reset` on a polar axes resets `ThetaColor`, `ThetaDir`, `ThetaZeroLocation`, `RAxisLocation` and the other polar properties.
- Text is drawn on the nearest screen pixel of its anchor, and a `'baseline'` or `'cap'` text keeps its baseline on the anchor at every font size: texts no longer sit 1 px left and 1 to 2 px low.
- The plot box of a 2-D axes is drawn with its edges between screen pixels on a scaled display: a box or origin line no wider than a screen pixel fills the pixel inside each edge, a wider one is centred on the edge, and data at the axis limits lands on the edge (the box was up to 0.9 screen pixel too narrow on each side at 125 %). Positions and other values read back are unchanged.
- An installed font such as Georgia, Verdana, Calibri or Segoe UI is measured and drawn with its own face, no longer with Arial or Times. A font name that no installed font has draws text with the serif face; a ui control keeps the default sans face.
- A line made by `line` and a surface made by `surface` have no data source, table variable nor `DataTipTemplate`, unlike those made by `plot` and `surf`. `SelectionHighlight` of a figure, `ShadowColor` of a panel and `FontSizeMode` of a bubble legend are hidden properties: `get` no longer lists them.

### Fixed

- `plot3` with vectors and matrices drew wrong data: it flattened a matrix that already had the right size. It now draws one line per column, or one line per row when the vectors match the number of columns only.
- `scatter` and `scatter3` with matrix data give each column its own color-order color when arguments follow the data, such as a marker size or `'filled'`, instead of the first color for every column, and split a size matrix by column and an RGB matrix by row, one per column. They also accept a size vector with one value per point of a column, and a coordinate vector shared by the columns (or rows) of matrix coordinates. A size matrix with vector coordinates draws one series per column (or row) of sizes.
- Annotation arrow heads take `HeadLength` and `HeadWidth` in points, the vback heads are three quarters as wide with their own notch depths, and the 'fourstar', 'rose', 'astroid', 'hypocycloid' and 'deltoid' heads draw their own shapes (an eight-sided star, a four-leaf rose, an astroid, a three-cusp curve).
- `getframe` captures a figure holding only annotations at the device scale, as one with an axes.
- Lines and surfaces made by `line`, `surface`, `pcolor`, `bar3`, `bar3h` and `ribbon` have no `BrushData`, and `findobj` and `findall` with `-property` skip the properties these objects lack.
- `pie` draws each slice in even steps of at most 3.6 degrees, with its first point at the cosine of a quarter turn, and the label of an exploded slice moves with it.
- `polaraxes` kept its automatic limits, ticks, tick labels and colors when values for them were given at its creation (`polaraxes('RTickLabel', {})`, `polaraxes('ThetaColor', 'r')`).
- `duration + datetime` returns a `datetime`, like `datetime + duration`.
- `ismember` with a cell array of character vectors or a string array returns `TF` and `LOC` of the size of `A`, not as a row.
- A `uigridlayout` placed in a cell of another `uigridlayout` fills that cell.
- Exploded `piechart` wedges and the color squares of its legend were drawn mirrored vertically.
- `bubblecloud` with `EdgeColor` `'flat'` draws each edge in the color of its group, whatever `FaceColor` is.
- Closing a web figure while it was processing a message could crash Nelson: the client id and the cookies of the connection are now read before the connection can be reused.
- Closing the desktop window while code runs (an animated demo, a timer, `input`) stops that code and quits: the figures close and no `nelson-gui` process is left.
- `TolX` set with `optimset` was ignored by `fminsearch`, `fminbnd` and `fzero`, and `TolFun` by `fminsearch`.
- NFlow: Run, Pause, Stop and Reset of the Simulation menu did nothing; only the toolbar and the keyboard ran them.
- A script that gives a shown figure a new size through `Position` leaves the bottom left corner of its drawing area where `Position` says: the window grows or shrinks at its top and right edges, also when the same statement moves it. `Position` reads back as set, and a figure without menu bar and toolbar, or without axes, takes its new size instead of keeping the old one.
- A function called by its name alone, without parentheses (`s = whos;`, `r = who;`, or a function that reads the variables of its caller with `evalin`), sees the variables of the function or script that calls it, and its changes to them come back, as with `name()`.

### Removed

- The undocumented `__asserts_name__` aliases of the `asserts.*` functions.

## 2.0.0 - (UNRELEASED)

Nelson 2.0 is a major release. Existing scripts run faster, larger projects can use packages and classes, and Nelson runs in a web browser. This release also includes NFlow, a block diagram editor for modeling and simulation.

### Added

#### Language

- Bytecode engine: loops and recursive functions run much faster, without changes to existing scripts.
- Object-oriented programming with `classdef`: value and handle classes, inheritance, enumerations, events and listeners, property validation, custom indexing, save and load.
- Packages, `import`, nested functions, local functions in scripts, and `arguments` blocks for input validation.
- Direct indexing of a call result, for example `f().Field` or `f()(1)`.

#### NFlow (1.0.0-beta.1)

- Block diagram editor for continuous, discrete, and physical (electrical, mechanical, thermal) models.
- Simulation from the editor or from scripts with `sim`, `linmod`, and `trim`, with fixed-step and adaptive solvers.
- Code generation of `ode2`, `ode3`, `ode5`, `ode8`, `ode1be` and `ode23`, with the steps of the simulation.
- C and Rust code generation, FMI 2.0/3.0 and SSP import and export.
- The bundled FMI 2.0 and FMI 3.0 example FMUs include a Windows ARM64 library.
- Model file format `nflow-3`, frozen for this release.

#### Web (preview)

- Web desktop: Command Window, editor, workspace, and figures in a browser or in the `nelson-webview` window.
- WebAssembly build: Nelson runs entirely in a browser, with no installation and no server.

#### Desktop

- Debugger in the editor on the Qt and web desktops: breakpoints, stepping, and variable inspection.
- Notebooks (`.nlx`) with code, results, and text.
- Gallery of animated demos and a documentation window.

#### Data analysis

- `datetime`, `duration`, and `calendarDuration` with time zones and calendar arithmetic.
- `table`, `timetable`, and `timeseries` with joins, grouping, and missing data handling.
- `categorical` arrays.
- Statistics: distribution fitting, regression, hypothesis tests, clustering, and classification.
- 2-D and 3-D image processing.

#### Scientific computing

- ODE solvers (`ode45`, `ode15s`, ...), delay differential equations (`dde23`), and boundary value problems (`bvp4c`).
- Optimization: `fminsearch`, `fmincon`, `fsolve`, `linprog`, `quadprog`, and problem-based modeling.
- Optional GPU computing with `gpuArray` on Windows, Linux, and macOS, without depending on a proprietary GPU stack.
- `gpuArray` on WebGPU: `arrayfun` of whole functions, WGSL kernels with `parallel.gpu.WGSLKernel`, mixed-radix FFT, `pagefun`, sparse matrices with their products, sums, blocks, indexing, concatenation and iterative solvers (`pcg`, `bicgstab`, `cgs`, `bicg`, `qmr`, `gmres`, `minres`, `lsqr`, `lsmr`) on the device, sparse creators with `'like'`.

#### Graphics and user interfaces

- Pie, donut, bubble, polar, and box charts, `isosurface`, annotations, and lighting.
- `uifigure` components: panels, tabs, grids, sliders, gauges, tables, and trees.
- `getpixelposition` and `setpixelposition`: read and set the position of a figure, container, control, or axes in pixels, whatever its `Units`.

#### Interoperability

- `.xlsx` read and write on every platform, and optional NetCDF and Parquet support.
- `readlines`, `writelines`, and partial loading and saving of MAT-files with `matfile`.
- `nelson.io.zip`, `nelson.io.zstd`, `nelson.io.gzip` and `nelson.io.tar`: read and write ZIP entries, tar archives (plain, gzip or Zstandard), gzip and Zstandard data without extracting files, with `fopen` file identifiers on entries and compressed data, password-protected ZIP archives (WinZip AES and traditional encryption) and http/https sources.
- Python package to drive Nelson from Python, with NumPy and pandas conversion.
- `nelson.os.Process`: start an external program and stream its standard input and output without blocking.
- AI assistant toolkit under the `nelson.ai` namespace: `nelson.ai.ask`/`options`/`models` (Ollama, OpenAI-compatible, codex-cli), `nelson.ai.agent` (agentic loop), `nelson.ai.skills`, `nelson.ai.mcp.server`/`info`/`call` (MCP server and in-process tools), and `nelson.ai.acp.connect`/`prompt`/`close` (Agent Client Protocol client over `nelson.os.Process`).
- Optional `compiler` module to build standalone applications and installers from `.m` files.

#### Developer tools

- `checkcode`, `nelson-lint`, and `nelson-lsp`.
- `nelson.unittest` reports in HTML, JSON, JUnit XML, and TAP13.
- `nmm`: dependency resolution, lockfiles, and publishing.

### Changed

- Breaking: `end` is required to close blocks, and a file whose name differs from its function name raises an error.
- Breaking: `isapprox` compares element by element and takes a tolerance level or `AbsoluteTolerance`/`RelativeTolerance`; the previous behavior is `isapproxnorm`.
- Linear algebra (`\`, `/`, `lu`, `det`, `chol`) is faster, handles `NaN`/`Inf` and edge cases more consistently, and gives the same results on every platform for small matrices.
- More options for existing functions: `'like'` for `eps`, `realmax`, `intmax`, ..., `save -struct`, `'Tolerance'`, `'MaxIterations'`, `'SubspaceDimension'` and start vectors for `eigs` (`'StartVector'`) and `svds` (`'LeftStartVector'`, `'RightStartVector'`), full matrices in `svds`, unsorted points in `interp1` and `spline`, `hgtransform` parents for `plot`, `surf`, `patch`, and `text`.
- A function file on the path always takes precedence over a built-in of the same name.
- `filewrite` is about 6 times faster on large text.
- `patch` no longer widens manual axes limits (`XLim`, `YLim`, `ZLim`) to include the new patch.
- `xlim`, `ylim` and `zlim` accept and return `datetime` limits on datetime axes; `image`, `imagesc` and `imshow` fix manual limits to the image and leave a held axes unchanged.
- `'characters'` units of figures, axes and UI components use a 7 by 15 point cell (28/3 by 20 pixels), as the root `ScreenSize` already did, instead of 8 by 16 pixels.
- `Position`, `InnerPosition` and `OuterPosition` of figures, axes, charts, layouts, legends, colorbars, `uicontrol` and UI components, and `Position` of `rectangle`, accept only four finite numeric values with a non-negative width and height.
- `heatmap` takes a figure, a UI container or a tiled layout as parent (no longer an axes), as first argument or with `'Parent'`, replaces the current axes of that container and is reported as a child of the container (`Children`, `findobj`, `gca`, `Parent`); `title`, `xlabel`, `ylabel`, `grid`, `colormap`, `clim` and `colorbar` act on the chart, `delete` removes it with its colorbar; `line` and `hggroup` given a `'Parent'` no longer create an axes in the current figure.
- `drawnow`, `pause`, `figure`, `waitfor` and the prompt run every pending graphics and timer callback instead of one per call.
- `eigs` and `svds` no longer stop with an error when ARPACK reaches its iteration limit: they return the values that converged, `NaN` for the others, and a warning, or a `flag` output (`[V, D, flag] = eigs(...)`). ARPACK is now also used on Windows ARM64.
- `ishermitian` accepts sparse matrices, real or complex.
- `issymmetric` accepts sparse matrices, and its tolerance form `issymmetric(A, tol)` bounds the difference between `A(i, j)` and `A(j, i)` in both directions.

### Removed

- COM support on Windows (`com_engine` module). Excel files are read and written with the native `.xlsx` functions.
- Nelson in the cloud (`sio_client` module), replaced by the web desktop and the WebAssembly build.
- Gateway generator (`nig` module).
- Chocolatey and Scoop packaging scripts have been moved to a separate repository.

## Previous changelog

[Changelog v1.x.x](CHANGELOG-1.x.x.md)

[Changelog v0.7.x](CHANGELOG-0.7.x.md)

[Changelog v0.6.x](CHANGELOG-0.6.x.md)

[Changelog v0.5.x](CHANGELOG-0.5.x.md)

[Changelog v0.4.x](CHANGELOG-0.4.x.md)

[Changelog v0.3.x](CHANGELOG-0.3.x.md)

[Changelog v0.2.x](CHANGELOG-0.2.x.md)

[Changelog v0.1.x](CHANGELOG-0.1.x.md)
