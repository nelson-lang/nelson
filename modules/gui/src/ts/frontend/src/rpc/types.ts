//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Shared RPC payload types for the nelson-gui protocol.
// The same method names are implemented by the C++ backend (webui_bind 'rpc')
// and by the standalone mock engine.
export interface PingResult {
  pong: boolean;
  backend: string;
  version: string;
}
//=============================================================================
// External URLs mirrored from etc/defaults.conf, carried in app.capabilities so
// the frontend keeps a single source rather than hardcoding them per component.
export interface ConfigUrls {
  website: string;
  modulesRegistry: string;
  issues: string;
  docbook: string;
  update: string;
  newsfeed: string;
  releases: string;
}
//=============================================================================
export interface AppCapabilitiesResult {
  nflow: boolean;
  // AI assistant UI enabled via NELSON_ASSISTANT_AI=1 (off by default): gates the
  // assistant rail icon, View entry and the editor/notebook helpers.
  assistant?: boolean;
  // nmm_gui module configured: exposes the Window > Package Manager panel.
  packageManager?: boolean;
  // Installed packages with a newer registry version, as last computed by the
  // Package Manager window in this session (0 until then): shown as a badge.
  packageUpdates?: number;
  launchMode?: 'webview' | 'browser' | 'server' | 'none';
  // Default external URLs from etc/defaults.conf (engine-authoritative).
  urls?: ConfigUrls;
}
//=============================================================================
export interface DiagnosticsInfoResult {
  backend: {
    name: string;
    version?: string;
    launchMode?: 'webview' | 'browser' | 'server' | 'none';
  };
  runtime?: {
    name: string;
    profile?: string;
    buildId?: string;
  };
  delivery?: {
    files?: number;
    totalBytes?: number;
    startupBytes?: number;
    onDemandBytes?: number;
  };
  capabilities?: {
    modules: string[];
    capabilities: string[];
    features: Record<string, boolean>;
    limits: Record<string, number>;
    unavailable: string[];
  };
  persistence?: {
    commandHistory: boolean;
    preferencesPath?: string;
    workspacePath?: string;
  };
  browser?: {
    userAgent?: string;
    platform?: string;
    features: Record<string, boolean>;
    unsupported: string[];
    notes: string[];
  };
}
//=============================================================================
export interface ProgressDialogPush {
  id: number;
  visible: boolean;
  title: string;
  message: string;
  value: number;
  minimum: number;
  maximum: number;
  indeterminate: boolean;
}
//=============================================================================
export interface TermInputParams {
  line: string;
}
//=============================================================================
export interface CompletionResult {
  prefix: string;
  builtin: string[];
  macros: string[];
  variables: string[];
  files: string[];
}
//=============================================================================
export interface WorkspaceVarSummary {
  name: string;
  className: string;
  size: [number, number];
  bytes: number;
  value: string; // short preview
}
//=============================================================================
export interface WorkspaceListResult {
  scope: string;
  variables: WorkspaceVarSummary[];
}
//=============================================================================
export interface HistoryListResult {
  entries: string[];
}
//=============================================================================
export interface NewsfeedItem {
  title: string;
  link: string;
  date: string;
  summary: string;
  image: string;
}
//=============================================================================
export interface NewsfeedFeed {
  title?: string;
  link?: string;
  url?: string;
  items?: NewsfeedItem[];
}
//=============================================================================
export interface NewsfeedListResult {
  feed: NewsfeedFeed;
}
//=============================================================================
export interface FsEntry {
  name: string;
  path: string;
  isDir: boolean;
  size: number;
}
//=============================================================================
export interface FsListResult {
  cwd: string;
  entries: FsEntry[];
}
//=============================================================================
export interface FsCwdResult {
  cwd: string;
  separator: string;
  recentDirectories: string[];
}
//=============================================================================
export type FsDialogMode = 'open' | 'save' | 'dir';
export interface FsDialogStartResult {
  directory: string;
}
//=============================================================================
export type CellValue = number | string | boolean | null;
export interface VarOpenResult {
  name: string;
  className: string;
  rows: number;
  cols: number;
  columns: string[]; // column headers (for tables/structs), else 1..cols
  editable: boolean;
  kind: 'matrix' | 'char' | 'string' | 'cell' | 'struct' | 'table' | 'text';
  // For kind 'text' (sparse / N-D / function handle / classdef): the full
  // display() dump, shown read-only instead of a grid.
  text?: string;
}
//=============================================================================
export interface VarBlockParams {
  name: string;
  row0: number;
  col0: number;
  rows: number;
  cols: number;
}
//=============================================================================
export interface VarBlockResult {
  row0: number;
  col0: number;
  cells: CellValue[][];
}
//=============================================================================
export interface VarSetCellParams {
  name: string;
  row: number;
  col: number;
  value: CellValue;
}
//=============================================================================
// figure WindowStyle. 'normal'/'modal'/'alwaysontop' live in a
// separate native window; 'docked' is a panel embedded in the desktop.
export type FigureWindowStyle = 'normal' | 'docked' | 'modal' | 'alwaysontop';
export interface FigureSummary {
  handle: number;
  title: string;
  windowStyle?: FigureWindowStyle;
}
//=============================================================================
export interface FigureListResult {
  figures: FigureSummary[];
}
//=============================================================================
// client.role tells a freshly loaded page whether it is the desktop or a
// standalone figure window (and, if so, which figure it hosts).
export interface ClientRoleResult {
  // 'notebook': the Notebook window of the Qt desktop, Notebook tabs only.
  // 'export': the window that only draws pictures of figures for the engine.
  role: 'desktop' | 'figure' | 'notebook' | 'export';
  handle?: number;
  // Launch mode of the backend. client.role resolves reliably at startup, unlike the
  // polled app.capabilities. Drives whether a new figure opens in its own native window.
  launchMode?: 'webview' | 'browser' | 'server' | 'none';
  // Figure window only: the interpreter was at its prompt when the page asked.
  engineIdle?: boolean;
}
//=============================================================================
export interface FigureImageResult {
  handle: number;
  // data URL (PNG in the real backend, SVG data URL in the mock)
  image: string;
  width: number;
  height: number;
  // true when the engine kept this figure alive so it can be rendered inline
  // with the interactive figure panel (the image is then only a fallback).
  interactive?: boolean;
}
//=============================================================================
export interface FigureEventParams {
  handle: number;
  type: 'mouse' | 'wheel' | 'resize';
  dx?: number;
  dy?: number;
  delta?: number;
  width?: number;
  height?: number;
}
//=============================================================================
// Native rendering: the backend serializes the figure as draw primitives (RenderWeb)
// instead of a raster image; the frontend replays them on a canvas.
// A primitive blob: base64 text in a JSON frame, raw bytes in a binary frame.
export type FigureBlob = string | Uint8Array;
type DrawPrimitiveShape =
  | { kind: 'rect'; x: number; y: number; w: number; h: number; fill: string }
  | {
      kind: 'line';
      x1: number;
      y1: number;
      x2: number;
      y2: number;
      stroke: string;
      width: number;
      dash?: number[];
    }
  // polyline / polygon / segments carry their vertices as a base64 little-endian
  // float32 blob (x0,y0,x1,y1,...) with `count` points, decoded by decodePointPairs.
  // Vertex-heavy plots (contourf, high-resolution curves) are dominated by these,
  // so the binary form is far smaller and cheaper than a JSON [[x,y],...] array.
  | {
      kind: 'segments';
      count: number;
      pointsB64: FigureBlob;
      stroke: string;
      width: number;
      dash?: number[];
    }
  | {
      kind: 'polyline';
      count: number;
      pointsB64: FigureBlob;
      stroke: string;
      width: number;
      dash?: number[];
    }
  | {
      kind: 'polygon';
      count: number;
      pointsB64: FigureBlob;
      fill: string;
      stroke?: string;
      width?: number;
    }
  | {
      kind: 'image';
      x: number;
      y: number;
      w: number;
      h: number;
      image?: string;
      imageId?: string;
      rgba?: string;
      rgbaAttachment?: string;
      rgbaBytes?: ArrayBuffer;
      bitmap?: ImageBitmap;
      imageWidth?: number;
      imageHeight?: number;
    }
  | { kind: 'clip'; x: number; y: number; w: number; h: number }
  | { kind: 'clipSave' }
  | { kind: 'clipRestore' }
  // What follows is painted again over the texts, in order (a panel over the axes).
  | { kind: 'topLayer' }
  // Marker batch: N markers of one shape as a base64 binary blob (20 bytes per
  // point: x, y, radius as little-endian float32, then fill RGBA and outline RGBA
  // as four bytes each), so a several-thousand-point scatter ships as one compact
  // primitive instead of one polygon/stroke set per marker. `shape` is a
  // SymbolType; hasFace/hasEdge say which colour block is meaningful.
  | {
      kind: 'points';
      shape: number;
      hasFace: boolean;
      hasEdge: boolean;
      edgeWidth: number;
      count: number;
      data: FigureBlob;
    }
  // Rectangle batch (bar/histogram): N axis-aligned rects as a base64 binary blob
  // (16 bytes per rect: x, y, w, h little-endian float32) sharing one fill and one
  // outline, instead of a polygon + polyline per bar.
  | {
      kind: 'rects';
      count: number;
      data: FigureBlob;
      fill?: string;
      stroke?: string;
      width?: number;
      // Outline dash pattern in pixels; absent when solid.
      dash?: number[];
    }
  | {
      kind: 'text';
      x: number;
      y: number;
      text: string;
      align: 'left' | 'center' | 'right';
      color: string;
      size: number;
      rotation?: number;
      font?: string;
      bold?: boolean;
      italic?: boolean;
    };
// `axes` and `part` name the axes a primitive belongs to and its role there. A child of a
// 3-D axes also carries what projects it again under another view: the clip-space depth
// of each of its points (a float32 blob, or two numbers for a line), or for a text the
// page pixel and depth of the point it is attached to.
export type DrawPrimitive = DrawPrimitiveShape & {
  // Data of an axes: how many GPU meshes and grids were drawn before it.
  after?: number;
  axes?: number;
  part?: number;
  depthsB64?: FigureBlob;
  depths?: number[];
  anchor?: number[];
};
//=============================================================================
export type FigureWebGlFloatArray = number[] | Float32Array;
// Colours are float RGBA in [0, 1], or uint8 RGBA when they come from a binary frame.
export type FigureWebGlColorArray = FigureWebGlFloatArray | Uint8Array;
export type FigureWebGlIndexArray = number[] | Uint16Array | Uint32Array;
export type FigureWebGlIndexType = 'uint16' | 'uint32';
export interface FigureWebGlMesh {
  id: number;
  revision: string;
  // Content revision of each buffer; a frame carries only the buffers that changed.
  positionsRevision?: string;
  colorsRevision?: string;
  indicesRevision?: string;
  positions?: FigureWebGlFloatArray;
  vertexColors?: FigureWebGlColorArray;
  triangleIndices?: FigureWebGlIndexArray;
  lineIndices?: FigureWebGlIndexArray;
  positionsBase64?: string;
  vertexColorsBase64?: string;
  // Compact wire form: positions as normalized base64 float16 with a per-axis
  // bounding box to restore them, vertex colours as base64 uint8. Decoded back to
  // float32 for the GPU pipeline. See figureWebGlGeometry.
  positionsF16?: string;
  positionBBox?: number[]; // [minx, miny, minz, maxx, maxy, maxz]
  vertexColorsU8?: string;
  triangleIndicesBase64?: string;
  lineIndicesBase64?: string;
  triangleIndexType?: FigureWebGlIndexType;
  lineIndexType?: FigureWebGlIndexType;
  positionsLength?: number;
  vertexColorsLength?: number;
  triangleIndicesLength?: number;
  lineIndicesLength?: number;
  model: number[];
  projection: number[];
  viewport: [number, number, number, number];
  lineColor: [number, number, number, number];
  lineWidth: number;
  drawFaces: boolean;
  // When true, the line pass colours each segment from the mesh's per-vertex
  // vertexColors (interpolated start->end) instead of the uniform lineColor, so a
  // colormap-coloured wireframe keeps its edge colours. Ignored without vertexColors.
  lineVertexColors?: boolean;
  // Dash pattern of the lines in pixels (on, off, ...); absent or empty for a solid line.
  lineDash?: number[];
  // Clip-space depth the lines are brought nearer by (negative: pushed back).
  lineDepthBias?: number;
  // Set by the page for a mesh of a flat axes: how many later meshes cover it.
  depthLayer?: number;
  // Box the mesh is cut to, in the coordinates of its positions: xmin, xmax, ymin, ymax,
  // zmin, zmax. Absent when the mesh is drawn whole.
  clip?: number[];
}
//=============================================================================
// A uicontrol described by the engine. The desktop builds a real HTML control from
// it so it stays interactive.
// Look of a uitable data cell.
export interface TableCellStyle {
  background: string;
  color: string;
  bold: boolean;
  italic: boolean;
  // CSS font-family list, empty for the table font
  fontFamily: string;
  align: 'left' | 'center' | 'right' | string;
}

export interface UIControl {
  handle: number;
  style:
    | 'pushbutton'
    | 'togglebutton'
    | 'checkbox'
    | 'radiobutton'
    | 'edit'
    | 'text'
    | 'slider'
    | 'popupmenu'
    | 'listbox'
    | 'frame'
    | string;
  text: string;
  items?: string[];
  tooltip?: string;
  background?: string;
  foreground?: string;
  units?: string;
  x: number;
  y: number;
  w: number;
  h: number;
  value: number;
  min: number;
  max: number;
  // font size in page pixels
  fontSize: number;
  // CSS font-family list from FontName (absent keeps the page font)
  fontFamily?: string;
  bold?: boolean;
  italic?: boolean;
  enabled: boolean;
  // Enable === 'inactive': the control looks normal (enabled) but must not
  // react to user input. ButtonDownFcn still fires. Present only when true.
  inactive?: boolean;
  // Label placement of pushbutton / togglebutton (absent means centered).
  hAlign?: 'left' | 'center' | 'right' | string;
  vAlign?: 'top' | 'center' | 'bottom' | string;
  // True-color icon of a pushbutton / togglebutton: base64 of packed RGBA8 rows.
  icon?: { width: number; height: number; rgba: string };
  // ValueChangingFcn is set: the page sends the live value while the user drags or types
  changing?: boolean;
  // Editable 'off' of a field: shown, not editable
  readOnly?: boolean;
  // Right-click context menu (uicontextmenu) attached to this control.
  contextMenu?: MenuNode[];
  // handle of that uicontextmenu: its opening runs ContextMenuOpeningFcn
  contextMenuHandle?: number;
  // What the viewport of a scrollable container cuts off: top, right, bottom, left.
  clipInset?: number[];
  // Rich payload for widgets that don't fit the flat descriptor (uitable,
  // uitree, uigauge/uiknob/uislider scale). Present only for those styles.
  data?: {
    // 'scrollbars' entry of a scrollable container (its handle): what it shows.
    scroll?: ScrollState;
    // uitable: labels and sizes in pixels, resolved by the engine. An empty
    // columns list or a zero rowHeaderWidth hides that header.
    columns?: string[];
    columnWidths?: Array<number | null>;
    // Data column (0-based) shown at each display position; edits name display columns.
    columnOrder?: number[];
    // the user may drag a column header to another position
    rearrangeable?: boolean;
    // rows in the order of the last sort; rows and edits name drawn rows
    rows?: string[][];
    editable?: boolean[];
    // ColumnSortable per display position: a click on the header sorts the rows by it
    sortable?: boolean[];
    // display position the rows are sorted by (-1: none), and the direction
    sortColumn?: number;
    sortAscending?: boolean;
    // logical values drawn as check boxes, per drawn row: 1 or 0, -1 for another cell
    checks?: number[][];
    // uitree: Editable is on, a double-click renames a node
    editableNodes?: boolean;
    headerHeight?: number;
    rowHeight?: number;
    rowHeaderWidth?: number;
    rowLabels?: string[];
    numberedRows?: boolean;
    // row k is painted with rowColors[k % rowColors.length]
    rowColors?: string[];
    // uitable: resolved cell looks (stripes merged with addStyle rules) and,
    // for each row, the index of the look of each cell
    styles?: TableCellStyle[];
    cellStyles?: number[][];
    // uitable: header and row number colors of the figure theme, and the color of
    // the area left empty below the rows (the first row color)
    headerColor?: string;
    headerTextColor?: string;
    rowNumberColor?: string;
    emptyColor?: string;
    dark?: boolean;
    nodes?: TreeNode[];
    // uitree 'checkbox': each node shows a check box
    checkbox?: boolean;
    multiselect?: boolean;
    selected?: number[];
    // uicontrol slider: [minor major] fractions of the range for the arrow and page keys
    sliderStep?: [number, number];
    // uicontrol listbox: 1-based index of the item shown at the top
    listboxTop?: number;
    // uigauge / uiknob / uislider scale, aligned on the Qt widgets.
    shape?: 'circular' | 'linear' | 'semicircular' | 'ninetydegree' | string;
    vertical?: boolean;
    // uiswitch face: 'slider', 'toggle' or 'rocker'
    kind?: string;
    discrete?: boolean;
    major?: number[];
    minor?: number[];
    labels?: string[];
    range?: number[];
    // uitabgroup header placement, matching the native TabLocation property.
    tabLocation?: 'top' | 'bottom' | 'left' | 'right' | string;
    // thickness of the tab bar the engine keeps out of the page area
    tabBarSize?: number;
    // uitabgroup: bar and border colors of the figure theme; per tab, the title
    // color (its ForegroundColor) and the page color shown by the selected button
    barColor?: string;
    borderColor?: string;
    tabColors?: string[];
    tabBackgrounds?: string[];
    // CSS color of the page of the selected tab: its label stands out on it
    pageColor?: string;
    // uiimage: image address (data URL or web address), ScaleMethod, and the URL
    // opened on click (uiimage, uihyperlink)
    src?: string;
    scaleMethod?: string;
    url?: string;
    // WordWrap of uilabel, uibutton, uicheckbox, uiradiobutton and uihyperlink
    wordWrap?: boolean;
    // Interpreter of uilabel, uibutton, uiradiobutton and uitogglebutton when it is not 'none'
    interpreter?: 'tex' | 'latex' | 'html' | string;
    // the same text set as math by the engine, drawn by the picture of the figure
    math?: UIMathLayout;
    // Placeholder of uieditfield, uispinner, uidropdown, uidatepicker and uitextarea:
    // the hint shown while the field is empty
    placeholder?: string;
    // uispinner and numeric uieditfield: the full Value, put in the box while it is edited
    // (text holds Value as ValueDisplayFormat prints it)
    editText?: string;
  };
}
//=============================================================================
// A text set as math by the engine: glyphs from the left of the block and from its baseline
// (y up), and its filled shapes as four corners [x0 y0 x1 y1 x2 y2 x3 y3].
export interface UIMathLayout {
  width: number;
  ascent: number;
  descent: number;
  runs: {
    t: string;
    x: number;
    y: number;
    size: number;
    family: string;
    bold: boolean;
    italic: boolean;
    centered: boolean;
    // its own color (TeX \color, the font and span tags of an 'html' text), else the text color
    color?: string;
  }[];
  rules: number[][];
}
//=============================================================================
export interface TreeNode {
  text: string;
  handle?: number;
  // nodes start collapsed; set by expand/collapse
  expanded?: boolean;
  // checkbox tree: true when the node is in CheckedNodes, 'mixed' when only some of its
  // descendants are
  checked?: boolean | 'mixed';
  children?: TreeNode[];
}
//=============================================================================
// One array of a surface grid: float32, row-major, values relative to `offset`.
export interface FigureSurfaceChannel {
  revision: string;
  width: number;
  height: number;
  offset: number;
  // Present only when the frame carries the array: raw bytes or base64 text.
  bin?: [number, number];
  base64?: string;
  values?: Float32Array;
}
export interface FigureSurfaceColormap {
  revision: string;
  count: number;
  bin?: [number, number];
  base64?: string;
  // RGBA bytes, one texel per colormap row.
  values?: Uint8Array;
}
// Image stretched over the faces of a surface grid, as RGBA bytes row by row.
export interface FigureSurfaceTexture {
  revision: string;
  width: number;
  height: number;
  bin?: [number, number];
  base64?: string;
  values?: Uint8Array;
}
export interface FigureSurfaceLighting {
  lights: { position: number[]; color: number[]; local: boolean }[];
  ambientColor: number[];
  ambient: number;
  diffuse: number;
  specular: number;
  exponent: number;
  reflectance: number;
}
export type FigureSurfaceColorMode = 'color' | 'none' | 'flat' | 'interp';
export type FigureSurfaceLightingMode = 'none' | 'flat' | 'gouraud';
// Ticks of one axis direction, in axes coordinates, with the metrics of their labels.
export interface FigureAxesRuler {
  ticks: number[];
  minorTicks: number[];
  labels: string[];
  labelWidths: number[];
  labelHeights: number[];
  color: string;
  grid: boolean;
  minorGrid: boolean;
  minorTick: boolean;
  hasLabel: boolean;
  labelRotation: number;
  // Axis label drawn as one plain line: height of its text, ascent and descent of its font
  // (the text is aligned by its line box), then its horizontal anchoring (0 left, 1 center,
  // 2 right), automatic when it follows the view.
  labelPlain: boolean;
  labelHeight: number;
  labelAscent: number;
  labelDescent: number;
  labelHorizontalAlignment: number;
  labelHorizontalAuto: boolean;
}
// What an axes draws around its data, in page units (pixels, CSS colours).
export interface FigureAxesDecorations {
  // Empty when the axes has no background.
  background: string;
  rulers: FigureAxesRuler[];
  xAxisAtBottom: boolean;
  yAxisAtLeft: boolean;
  box: boolean;
  boxFull: boolean;
  lineWidth: number;
  gridColor: string;
  minorGridColor: string;
  gridLineWidth: number;
  minorGridLineWidth: number;
  gridDash: number[];
  minorGridDash: number[];
  // Share of the longest side of the axes box, for 2-D then for 3-D views.
  tickLength: number[];
  // 0 follows the view, 1 points in, -1 points out.
  tickDirection: number;
  fontFamily: string;
  fontSize: number;
  fontBold: boolean;
  fontItalic: boolean;
  // A text is aligned by its line box: the ascent and descent of the font.
  fontAscent: number;
  fontDescent: number;
  outerPosition: number[];
}
// The camera of one axes as the engine painted it: what the page needs to project
// the axes again under another view.
export interface FigureAxesCamera {
  handle: number;
  limits: number[];
  dataAspectRatio: number[];
  plotBoxAspectRatio: number[];
  // Axes box in pixels of its frame (bottom-left origin), then in layout pixels.
  position: number[];
  layoutPosition: number[];
  view: number[];
  cameraPosition: number[];
  cameraTarget: number[];
  cameraUpVector: number[];
  cameraViewAngle: number;
  cameraPositionAuto: boolean;
  cameraTargetAuto: boolean;
  cameraUpVectorAuto: boolean;
  cameraViewAngleAuto: boolean;
  dataAspectRatioAuto: boolean;
  plotBoxAspectRatioAuto: boolean;
  perspective: boolean;
  reverse: boolean[];
  // Logarithmic rulers, whose limits are powers of ten; absent from older frames.
  logScale?: boolean[];
  clipping: boolean;
  // Seen straight from above: drawn as a 2-D plot.
  flat?: boolean;
  // Transform the engine reached, column-major.
  model: number[];
  projection: number[];
  viewport: number[];
  // Size of the frame the axes is drawn in, then its offset on the surface: from the
  // left, from the bottom and from the top.
  frame: number[];
  offset: number[];
  decorations?: FigureAxesDecorations;
  // First mesh and first surface grid drawn under this camera.
  meshMark: number;
  gridMark: number;
}
// A surface drawn from its vertex grid: the page builds faces, edges and normals.
export interface FigureSurfaceGrid {
  id: number;
  rows: number;
  cols: number;
  model: number[];
  projection: number[];
  viewport: [number, number, number, number];
  origin: [number, number, number];
  faceMode: FigureSurfaceColorMode;
  edgeMode: FigureSurfaceColorMode;
  faceColor: [number, number, number, number];
  edgeColor: [number, number, number, number];
  meshStyle: 'row' | 'column' | 'both';
  lineWidth: number;
  // Dash pattern of the edges in pixels (on, off, ...); absent for solid edges.
  edgeDash?: number[];
  faceLighting: FigureSurfaceLightingMode;
  edgeLighting: FigureSurfaceLightingMode;
  x: FigureSurfaceChannel;
  y: FigureSurfaceChannel;
  z: FigureSurfaceChannel;
  // Colormap-indexed colour data; 'z' when it is the Z array itself.
  color?: FigureSurfaceChannel | 'z';
  colormap?: FigureSurfaceColormap;
  texture?: FigureSurfaceTexture;
  clim?: [number, number];
  directMapping?: boolean;
  colorIsFloat?: boolean;
  lighting?: FigureSurfaceLighting;
  // Axes data limits: xmin, xmax, ymin, ymax, zmin, zmax.
  clip?: number[];
}
export interface FigureDisplayListResult {
  handle: number;
  width: number;
  height: number;
  controlLayoutWidth?: number;
  controlLayoutHeight?: number;
  // false for a figure whose Resize property is 'off' (a fixed-layout app): the
  // panel scales it to fit instead of resizing the drawing area.
  resizable?: boolean;
  // figure Theme ('light' or 'dark'): native control chrome follows it
  theme?: string;
  displaySignature?: string;
  layoutSignature?: string;
  primitives: DrawPrimitive[];
  webglMeshes?: FigureWebGlMesh[];
  surfaceGrids?: FigureSurfaceGrid[];
  axesCameras?: FigureAxesCamera[];
  controls?: UIControl[];
  matrixOnly?: boolean;
  // Figure menu bar: the figure's uimenu subtrees.
  menus?: MenuNode[];
  // Figure-level context menu (right-click the canvas).
  contextMenu?: MenuNode[];
  // handle of that uicontextmenu: its opening runs ContextMenuOpeningFcn
  contextMenuHandle?: number;
  // Axes with a context menu of their own, which wins over the figure one.
  axesContextMenus?: AxesContextMenu[];
  // uitoolbar rows of the figure, top to bottom.
  toolbars?: ToolbarNode[];
  // 3D axes: the surface is baked into `primitives` (Nelson's own projection).
  // `is3d` flags the figure as rotatable; `view` is the current [az, el] (deg).
  is3d?: boolean;
  // false for a figure without axes: its Insert menu offers no label, legend or colorbar
  hasAxes?: boolean;
  view?: [number, number];
  // One entry per axes so a drag rotates only the subplot under the cursor.
  // `rect` is [left, top, width, height] in normalized top-origin figure
  // fractions; `view` is that axes' current [az, el] in degrees.
  rotatableAxes?: RotatableAxes[];
  // the annotations the figure window can move and resize
  annotations?: {
    handle: number;
    kind: 'line' | 'box';
    position: [number, number, number, number];
  }[];
  // the frames of the selected axes, legends, colorbars and texts: box [left top width
  // height] in figure pixels from the top left; handles at the middles of the sides
  // too (sides); a text only moves (resizable false)
  selectionFrames?: SelectionFrame[];
  // Set when the figure defines WindowScrollWheelFcn: the script owns the
  // wheel, so the panel leaves its built-in wheel zoom off.
  hasScrollWheelCallback?: boolean;
  // MenuBar 'figure': the default menus of the window come before the menus of the user
  defaultMenus?: boolean;
  // the uimenu objects of the default menus, as the engine holds them
  defaultMenuTree?: MenuNode[];
  // Pointer of the figure when it is not the arrow: its name, or a custom shape
  pointer?: import('../panels/figurePointer').FigurePointer;
  // a function waits for the mouse of the figure (ginput, rbbox, waitforbuttonpress)
  blockingInput?: boolean;
  // Set when the figure ToolBar is 'none': the panel hides its navigation
  // tools and details bar, as the native figure window does.
  toolbarHidden?: boolean;
  // The exploration mode of the figure, set from the command line (zoom, pan,
  // rotate3d, datacursormode, brush) or from this page; the page takes it up
  // whenever its revision changes.
  interactionMode?: FigureInteractionMode;
}
//=============================================================================
export interface SelectionFrame {
  handle: number;
  box: [number, number, number, number];
  sides: boolean;
  resizable: boolean;
}
//=============================================================================
export interface FigureInteractionMode {
  mode: 'none' | 'zoom' | 'pan' | 'rotate' | 'datacursor' | 'brush' | 'plotedit';
  direction: 'in' | 'out';
  zoomMotion: 'horizontal' | 'vertical' | 'both';
  panMotion: 'horizontal' | 'vertical' | 'both';
  revision: number;
  // The mode object has a ButtonDownFilter, ActionPreCallback or ActionPostCallback:
  // the page reports the start and the end of each gesture ('modestart', 'modeend').
  hooks?: boolean;
  // RotateStyle of the rotation mode, absent for 'orbit'.
  rotateStyle?: 'box';
}
//=============================================================================
// What a scrollable container shows: its ScrollableViewportLocation (lower-left
// corner of the visible area in the content) and the range it can take, the size
// of the visible area and the bars, in pixels of the engine.
export interface ScrollState {
  x: number;
  y: number;
  minY: number;
  maxX: number;
  maxY: number;
  viewWidth: number;
  viewHeight: number;
  bar: number;
  vertical: boolean;
  horizontal: boolean;
}
//=============================================================================
export interface AxesContextMenu {
  handle: number;
  // [left, top, width, height] in normalized top-origin figure fractions.
  rect: [number, number, number, number];
  contextMenu: MenuNode[];
  contextMenuHandle: number;
}
//=============================================================================
// A button of an axes toolbar. builtin: the mode or action of the figure window it
// runs, when the user gave it no callback of their own.
export interface AxesToolbarEntry {
  handle: number;
  kind: 'push' | 'state';
  tooltip: string;
  value?: boolean;
  builtin?: string;
  // the toolbar has a SelectionChangedFcn: a click on a builtin button still reaches it
  selection?: boolean;
  iconName?: string;
  iconUrl?: string;
  icon?: { width: number; height: number; rgba: string };
}
//=============================================================================
export interface RotatableAxes {
  handle: number;
  rect: [number, number, number, number];
  view: [number, number];
  // The axes is not seen top-down or carries 3D data.
  is3d?: boolean;
  // The axes linkaxes or linkprop ties to this one, with the limits they share
  // ('x', 'y', 'z' letters): a pan or zoom of this axes moves them in the page too.
  linked?: { handle: number; dimensions: string }[];
  // PlotBoxAspectRatio of a 3-D axes: the outline turned by RotateStyle 'box'.
  boxAspect?: [number, number, number];
  // The axes toolbar: false when ax.Toolbar is empty or hidden, 'default' (or absent)
  // for the toolbar an axes starts with, otherwise its buttons from left to right.
  toolbar?: false | 'default' | AxesToolbarEntry[];
  // Set to false by disableDefaultInteractivity: no modeless drag-pan/rotate or wheel zoom.
  interactive?: boolean;
  // Set to false by the axes InteractionOptions: that single gesture is off.
  pan?: boolean;
  zoom?: boolean;
  rotate?: boolean;
  datatips?: boolean;
  brush?: boolean;
  // Set to false when the zoom, pan or rotation mode of the figure is not allowed in
  // this axes (setAllowAxesZoom and the like); the motion of the mode narrows
  // navigation.dimensions.
  modeAllowed?: boolean;
  // InteractionOptions RotateIndicator 'azimuthelevation': the view is shown while rotating.
  rotateIndicator?: boolean;
  // ax.Interactions set by hand: what a drag outside the modes does, false when the
  // wheel does not zoom, the dimensions whose rulers a drag pans, and the text editing.
  drag?: 'pan' | 'rotate' | 'regionzoom' | 'none';
  wheelZoom?: boolean;
  rulerPan?: string;
  // the side of the x and y rulers a drag pans along (rulerPan)
  rulers?: { x?: 'bottom' | 'top'; y?: 'left' | 'right' };
  edit?: boolean;
  // InteractionOptions that change a pan or zoom; absent for a free navigation in x and y.
  navigation?: AxesNavigation;
  // The points of the data tips of the axes, which a press can grab and drag.
  dataTips?: DataTipPoint[];
}
// The point of a data tip and the box of its rows ([left top width height]), in
// normalized top-origin figure fractions; `current` marks the tip created or moved last.
export interface DataTipPoint {
  handle: number;
  x: number;
  y: number;
  box?: [number, number, number, number];
  current?: boolean;
}
// The dimensions ('x', 'y', 'z' letters) a pan or zoom changes, and the outer limits
// [xmin xmax ymin ymax] a bounded pan or zoom keeps the view in (null when not set).
export interface AxesNavigation {
  dimensions: string;
  // the dimensions of the pan, wheel zoom and box zoom outside the modes, when
  // ax.Interactions narrows them
  panDimensions?: string;
  zoomDimensions?: string;
  regionDimensions?: string;
  panBounds?: (number | null)[];
  zoomBounds?: (number | null)[];
}
//=============================================================================
export interface ToolNode {
  handle: number;
  toggle: boolean;
  state: boolean;
  tooltip: string;
  enabled: boolean;
  separator: boolean;
  icon?: { width: number; height: number; rgba: string };
  iconUrl?: string;
  // an icon of the axes toolbar, drawn by the page
  iconName?: string;
}
export interface ToolbarNode {
  handle: number;
  background?: string;
  tools: ToolNode[];
}
//=============================================================================
export interface MenuNode {
  handle: number;
  text: string;
  separator?: boolean;
  checked?: boolean;
  disabled?: boolean;
  hasCallback?: boolean;
  // the Tag of an item of the default figure menus
  tag?: string;
  // the key that, with Ctrl (Cmd on macOS), runs the item
  accelerator?: string;
  children?: MenuNode[];
}
//=============================================================================
// editor.stat: one version of a file on disk; version changes whenever the file does
export interface EditorFileStamp {
  exists: boolean;
  version: string;
  size: number;
}
export interface EditorOpenResult {
  path: string;
  content: string;
  language: string;
  stamp?: EditorFileStamp;
}
export interface EditorSaveResult {
  ok: boolean;
  stamp?: EditorFileStamp;
}
//=============================================================================
// debugger.state: where and why the debugger is paused (same fields as the Qt editor)
export type DebugStopReason =
  | 'none'
  | 'breakpoint'
  | 'step'
  | 'keyboard'
  | 'pause'
  | 'error'
  | 'runToLine';
export interface DebuggerStackFrame {
  file: string;
  line: number;
  function: string;
}
export interface DebuggerState {
  // a debug session is active (paused, or stepping)
  running: boolean;
  // execution is paused at the K>> prompt
  paused: boolean;
  currentLine: number | null;
  currentFile: string | null;
  currentColumn: number;
  function: string;
  reason: DebugStopReason;
  errorIdentifier: string;
  errorMessage: string;
  canStep: boolean;
  stack: DebuggerStackFrame[];
  revision: number;
  breakpointsRevision: number;
}
//=============================================================================
export interface BreakpointInfo {
  id: number;
  line: number;
  enabled: boolean;
  condition: string;
  file?: string;
  function?: string;
}
//=============================================================================
export interface BreakpointsResult {
  file: string;
  lines: number[];
  breakpoints: BreakpointInfo[];
  // toggle/set: the line acted on, and whether a breakpoint was added
  line?: number;
  added?: boolean;
  error?: string;
}
//=============================================================================
export interface AllBreakpointsResult {
  breakpoints: BreakpointInfo[];
  errorBreakpoints: { error: boolean; caughtError: boolean };
  revision: number;
}
//=============================================================================
export type DebuggerCommand =
  | 'step'
  | 'stepIn'
  | 'stepOut'
  | 'continue'
  | 'quit'
  | 'pause'
  | 'runToLine';
//=============================================================================
export interface DebuggerEvaluateResult {
  ok: boolean;
  text: string;
  error: string;
}
//=============================================================================
