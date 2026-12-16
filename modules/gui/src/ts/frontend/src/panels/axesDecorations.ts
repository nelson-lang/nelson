//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// What a 3-D axes draws around its data (background, grids, box, ticks and their labels),
// laid out on the page exactly as the engine does it for a given projection.
import type { DrawPrimitive, FigureAxesCamera, FigureAxesDecorations } from '../rpc/types';
import { projectToPixels, type AxesProjection } from './axesCamera';
//=============================================================================
// Axes parts, as the engine numbers them on its primitives.
export const AXES_PART = {
  background: 1,
  grid: 2,
  lines: 3,
  ticksX: 4,
  ticksY: 5,
  ticksZ: 6,
  labelX: 7,
  labelY: 8,
  labelZ: 9,
  title: 10,
  children: 11,
} as const;
export type AxesPartPrimitives = Map<number, DrawPrimitive[]>;
// Where an axis label goes: baseline anchor in page pixels, rotation in degrees.
export interface AxesLabelPlacement {
  x: number;
  y: number;
  rotation: number;
  align: 'left' | 'center' | 'right';
}
// Line segments of a decoration part in axes coordinates: x, y, z of both ends of each.
export interface AxesLineSet {
  part: number;
  data: number[];
  color: string;
  width: number;
  dash: number[];
}
export interface AxesDecorationLayout {
  // Primitives of the background, grid, line and tick parts.
  parts: AxesPartPrimitives;
  // The grid and line parts before projection, for a renderer that draws them in depth.
  lineSets: AxesLineSet[];
  // Placement of the plain axis labels, by part.
  labels: Map<number, AxesLabelPlacement>;
}
const ALIGNMENTS = ['left', 'center', 'right'] as const;
// Rules of the engine for the rulers of a 3-D view, in pixels unless named otherwise.
// A projected length under this is an edge-on view.
const EDGE_ON_PIXEL_LENGTH = 0.5;
// An edge within this angle of the screen axes leaves the box square on the screen.
const SCREEN_ALIGNED_EDGE_DEGREES = 1e-6;
// Gap between a ruler and its tick labels, in em of the axes font, before its growth.
const TICK_LABEL_GAP_EM = 0.2;
// Below this angle from level the ticks of a flat ruler count as pointing down (or up).
const FLAT_TICK_LABEL_ANGLE = 10.5;
// Ticks closer than this angle to their ruler put the labels across the ruler.
const ACROSS_TICK_LABEL_ANGLE = 11.0;
// Gap past the tick labels of the x and y rulers, and of the vertical one in points.
const XY_LABEL_GAP_3D = 3.5;
const Z_LABEL_GAP_POINTS_3D = 1.0;
// Anchor of a flat x or y label aligned to a side: a quarter of the ruler from its lower end,
// moved sideways and down by these font shares.
const XY_LABEL_ALONG_3D = 0.25;
const XY_LABEL_SIDE_EM_3D = 1.2;
const XY_LABEL_DROP_EM_3D = 1.425;
const XY_LABEL_DROP_BASE_3D = 3.0;
type Point = [number, number];
type Triple = [number, number, number];
//=============================================================================
// The box edges each ruler runs along, picked from the viewing direction.
interface AxisEdges {
  x1: Triple;
  x2: Triple;
  y1: Triple;
  y2: Triple;
  z1: Triple;
  z2: Triple;
}
//=============================================================================
// The view a camera looking straight down or up turns its box by.
interface TopViewTurn {
  azimuth: number;
  elevation: number;
  up: number[];
  dataAspectRatio: number[];
  toPixels: (x: number, y: number, z: number) => Point;
}
//=============================================================================
// Rulers of a view from straight above or below that leave their quarter-turn sides: the
// level one to the top, the upright one to the right.
function quarterTurnRulerSides(turn: TopViewTurn, perspective: boolean): [boolean, boolean] {
  let levelSwapped = false;
  let uprightSwapped = false;
  const up = turn.up;
  const pastQuarter = Math.abs(turn.azimuth / 90 - Math.round(turn.azimuth / 90)) > 1e-12;
  const above = turn.elevation > 0;
  if (pastQuarter && up[0] < 0 && up[1] === 0) {
    levelSwapped = true;
    uprightSwapped = !above;
  } else if (pastQuarter && up[0] > 0 && up[1] === 0) {
    uprightSwapped = above;
  } else if (pastQuarter && up[0] === 0 && up[1] !== 0) {
    levelSwapped = !above;
  }
  if (perspective) {
    // the level ruler stays at the bottom, the upright one goes to the right on a quarter
    // turn and past it from above
    levelSwapped = false;
    uprightSwapped = above || !pastQuarter ? !uprightSwapped : uprightSwapped;
  }
  return [levelSwapped, uprightSwapped];
}
//=============================================================================
function axisEdges(
  model: number[],
  limits: number[],
  xAxisAtBottom: boolean,
  yAxisAtLeft: boolean,
  perspective = false,
  turn?: TopViewTurn
): AxisEdges {
  const flipX = (t: number) => (t === limits[0] ? limits[1] : limits[0]);
  const flipY = (t: number) => (t === limits[2] ? limits[3] : limits[2]);
  const flipZ = (t: number) => (t === limits[4] ? limits[5] : limits[4]);
  const x1: Triple = [0, 0, xAxisAtBottom ? limits[4] : limits[5]];
  const y1: Triple = [0, 0, yAxisAtLeft ? limits[4] : limits[5]];
  const x2: Triple = [0, 0, 0];
  const y2: Triple = [0, 0, 0];
  const z1: Triple = [0, 0, 0];
  const z2: Triple = [0, 0, 0];
  let m2 = model[2];
  let m6 = model[6];
  let m10 = model[10];
  const tie = 1e-9 * Math.max(Math.abs(m2), Math.abs(m6), Math.abs(m10));
  const straight = Math.abs(m2) <= tie && Math.abs(m6) <= tie;
  if (straight && turn && turn.up.length >= 2 && turn.dataAspectRatio.length >= 2) {
    // Straight down or up, a turned box puts its rulers where a camera tipped a little
    // towards the bottom of the screen does: the eye leans away from the up vector.
    const ux = turn.up[0] / turn.dataAspectRatio[0];
    const uy = turn.up[1] / turn.dataAspectRatio[1];
    const length = Math.hypot(ux, uy);
    if (length > 0 && Number.isFinite(length)) {
      const lean = m10 < 0 ? 1 : -1;
      m2 = (lean * ux) / length;
      m6 = (lean * uy) / length;
      const xLevel = Math.abs(m2) <= 1e-9;
      const xUpright = !xLevel && Math.abs(m6) <= 1e-9;
      if (xLevel) {
        m2 = -lean * m6;
      } else if (xUpright) {
        m6 = lean * m2;
      }
      if (xLevel || xUpright) {
        const [levelSwapped, uprightSwapped] = quarterTurnRulerSides(turn, perspective);
        if (xLevel ? levelSwapped : uprightSwapped) m6 = -m6;
        if (xLevel ? uprightSwapped : levelSwapped) m2 = -m2;
      }
    }
  }
  if (Math.abs(m2) > tie || Math.abs(m6) > tie) {
    if (Math.abs(m10) <= tie) m10 = 1;
    if (m10 > 0 && Math.abs(m2) <= tie) m2 = -m6;
    else if (m10 > 0 && Math.abs(m6) <= tie) m6 = m2;
  }
  // Same side when both signs agree, as the four cases of the engine reduce to.
  const xLow = x1[2] === limits[4];
  x1[1] = m10 > 0 === m6 > 0 ? (xLow ? limits[3] : limits[2]) : xLow ? limits[2] : limits[3];
  x2[1] = flipY(x1[1]);
  x2[2] = x1[2];
  const yLow = y1[2] === limits[4];
  y1[0] = m10 > 0 === m2 > 0 ? (yLow ? limits[1] : limits[0]) : yLow ? limits[0] : limits[1];
  y2[0] = flipX(y1[0]);
  y2[2] = y1[2];
  z1[0] = m6 > 0 ? limits[1] : limits[0];
  z1[1] = m2 > 0 ? limits[2] : limits[3];
  if (m10 >= 0) {
    z2[0] = m2 >= 0 ? limits[1] : limits[0];
    z2[1] = m6 >= 0 ? limits[3] : limits[2];
  } else {
    z2[0] = m2 >= 0 ? limits[0] : limits[1];
    z2[1] = m6 >= 0 ? limits[2] : limits[3];
  }
  if (m2 === 0 && m6 === 0) {
    x2[1] = flipY(x1[1]);
    x2[2] = x1[2];
    y2[0] = flipX(y1[0]);
  }
  // A perspective camera looking straight down or up sees the box in depth: the X and Y
  // rulers run along the top face, on the sides the up vector gives them, and Z rises at the
  // corner seen at the bottom left of the screen, towards the bottom right one, or at the top
  // left one, towards the bottom left, when the upright ruler is on the left.
  if (perspective && straight && turn && xAxisAtBottom && yAxisAtLeft) {
    x1[2] = limits[5];
    x2[2] = limits[5];
    y1[2] = limits[5];
    y2[2] = limits[5];
    const xLow = turn.toPixels(limits[0], x1[1], limits[5]);
    const xHigh = turn.toPixels(limits[1], x1[1], limits[5]);
    const yLow = turn.toPixels(y1[0], limits[2], limits[5]);
    const yHigh = turn.toPixels(y1[0], limits[3], limits[5]);
    const xUpright = Math.abs(xHigh[0] - xLow[0]) < Math.abs(xHigh[1] - xLow[1]);
    const uprightX = xUpright ? (xLow[0] + xHigh[0]) / 2 : (yLow[0] + yHigh[0]) / 2;
    const levelX = xUpright ? (yLow[0] + yHigh[0]) / 2 : (xLow[0] + xHigh[0]) / 2;
    const low = uprightX < levelX ? 1 : -1;
    let startCorner = 0;
    let towardCorner = 0;
    for (let corner = 0; corner < 4; corner++) {
      const cx = limits[corner & 1];
      const cy = limits[2 + (corner >> 1)];
      const [px, py] = turn.toPixels(cx, cy, limits[5]);
      if (corner === 0 || px - low * py < startCorner) {
        startCorner = px - low * py;
        z1[0] = cx;
        z1[1] = cy;
      }
      // the ticks point away from that corner
      const toward = low > 0 ? -(px + py) : px - py;
      if (corner === 0 || toward > towardCorner) {
        towardCorner = toward;
        z2[0] = cx;
        z2[1] = cy;
      }
    }
  }
  if (m6 === 0 && m10 === 0) {
    y2[0] = y1[0];
    y2[2] = flipZ(y1[2]);
    z2[0] = z1[0];
    z2[1] = flipY(z1[1]);
  }
  if (m2 === 0 && m10 === 0) {
    x2[1] = x1[1];
    x2[2] = flipZ(x1[2]);
    z2[0] = flipX(z1[0]);
    z2[1] = z1[1];
  }
  return { x1, x2, y1, y2, z1, z2 };
}
//=============================================================================
const pointsBlob = (points: number[]): Uint8Array =>
  new Uint8Array(new Float32Array(points).buffer);
//=============================================================================
function convexHull(points: Point[]): Point[] {
  const sorted = points
    .slice()
    .sort((a, b) => (a[0] === b[0] ? a[1] - b[1] : a[0] - b[0]))
    .filter(
      (point, index, all) =>
        index === 0 ||
        !(
          Math.abs(point[0] - all[index - 1][0]) < 1e-9 &&
          Math.abs(point[1] - all[index - 1][1]) < 1e-9
        )
    );
  if (sorted.length < 3) return [];
  const cross = (origin: Point, a: Point, b: Point) =>
    (a[0] - origin[0]) * (b[1] - origin[1]) - (a[1] - origin[1]) * (b[0] - origin[0]);
  const hull: Point[] = [];
  for (const point of sorted) {
    while (hull.length >= 2 && cross(hull[hull.length - 2], hull[hull.length - 1], point) <= 0) {
      hull.pop();
    }
    hull.push(point);
  }
  const lowerSize = hull.length;
  for (let i = sorted.length - 1; i >= 0; i--) {
    const point = sorted[i];
    while (
      hull.length > lowerSize &&
      cross(hull[hull.length - 2], hull[hull.length - 1], point) <= 0
    ) {
      hull.pop();
    }
    hull.push(point);
  }
  hull.pop();
  return hull.length < 3 ? [] : hull;
}
//=============================================================================
// Text alignment of a tick label from the direction it is pushed away from the axis.
function labelAlignment(dx: number, dy: number, rotation: number): [number, number] {
  const MIN = 0;
  const MEAN = 1;
  const MAX = 2;
  const angle = (Math.atan2(dy, dx) * 180.0) / Math.PI;
  let xalign = MIN;
  let yalign = MIN;
  if (Math.abs(angle) < 10) {
    yalign = MEAN;
  } else if (Math.abs(angle) > 170) {
    xalign = MAX;
    yalign = MEAN;
  } else if (angle >= 10 && angle < 80) {
    xalign = MIN;
  } else if (angle >= 80 && angle < 100) {
    xalign = MEAN;
  } else if (angle >= 100 && angle < 170) {
    xalign = MAX;
  } else if (angle <= -10 && angle > -80) {
    yalign = MAX;
  } else if (angle <= -80 && angle > -100) {
    xalign = MEAN;
    yalign = MAX;
  } else if (angle <= -100 && angle > -170) {
    xalign = MAX;
    yalign = MAX;
  }
  if (rotation !== 0.0) {
    // A rotated label pivots about the box edge nearest the axis.
    if (Math.abs(angle - 90.0) < 45.0 || Math.abs(angle + 90.0) < 45.0) {
      xalign = rotation > 0.0 ? MAX : MIN;
      yalign = angle >= 0.0 ? MIN : MAX;
    } else {
      yalign = MEAN;
    }
  }
  return [xalign, yalign];
}
//=============================================================================
// Horizontal anchoring of an in-plane axis label from its direction on screen.
function inPlaneLabelAlignment(sdx: number, sdy: number): number {
  const verticalSnapBand = Math.tan((7.5 * Math.PI) / 180.0);
  if (Math.abs(sdx) < Math.abs(sdy) * verticalSnapBand) return 1;
  return sdx * sdy > 1e-9 ? 0 : 2;
}
//=============================================================================
// Decorations of a 3-D axes under `projection`, the view being (azimuth, elevation).
export function layoutAxesDecorations(
  camera: FigureAxesCamera,
  projection: AxesProjection,
  azimuth: number,
  elevation: number
): AxesDecorationLayout | null {
  const decorations: FigureAxesDecorations | undefined = camera.decorations;
  if (!decorations || projection.renderedAs2D) return null;
  const limits = camera.limits;
  const model = projection.model;
  const frameHeight = camera.frame[1];
  const offsetX = camera.offset[0];
  const offsetTop = camera.offset[2] ?? 0;
  // Frame pixels, bottom-left origin, as the engine computes them.
  const toPixels = (x: number, y: number, z: number): Point => {
    const pixel = projectToPixels(model, projection.projection, projection.frameViewport, x, y, z);
    return [pixel[0], pixel[1]];
  };
  // Frame pixels to page pixels, top-left origin.
  const toPage = (point: Point): Point => [point[0] + offsetX, frameHeight - point[1] + offsetTop];
  const dataToPage = (x: number, y: number, z: number): Point => toPage(toPixels(x, y, z));
  const edges = axisEdges(
    model,
    limits,
    decorations.xAxisAtBottom,
    decorations.yAxisAtLeft,
    camera.perspective,
    {
      azimuth,
      elevation,
      up: camera.cameraUpVector,
      dataAspectRatio: camera.dataAspectRatio,
      toPixels,
    }
  );
  const seen = (a: Point, b: Point) => Math.abs(a[0] - b[0]) > 2 || Math.abs(a[1] - b[1]) > 2;
  const visible = [
    seen(
      toPixels(limits[0], edges.x1[1], edges.x1[2]),
      toPixels(limits[1], edges.x1[1], edges.x1[2])
    ),
    seen(
      toPixels(edges.y1[0], limits[2], edges.y1[2]),
      toPixels(edges.y1[0], limits[3], edges.y1[2])
    ),
    seen(
      toPixels(edges.z1[0], edges.z1[1], limits[4]),
      toPixels(edges.z1[0], edges.z1[1], limits[5])
    ),
  ];
  const parts: AxesPartPrimitives = new Map();
  const labels = new Map<number, AxesLabelPlacement>();
  const azimuthRadians = (azimuth * Math.PI) / 180.0;
  const sinElevation = Math.sin((elevation * Math.PI) / 180.0);
  // the screen directions of the x and y axes
  let xRight = Math.cos(azimuthRadians);
  let xUp = -sinElevation * Math.sin(azimuthRadians);
  let yRight = Math.sin(azimuthRadians);
  let yUp = sinElevation * Math.cos(azimuthRadians);
  const up = camera.cameraUpVector;
  if (
    Math.abs(Math.abs(elevation) - 90) <= 1e-12 &&
    up.length >= 3 &&
    up[2] === 0 &&
    (up[0] === 0) !== (up[1] === 0)
  ) {
    // straight above or below with an up vector along x or y, the rulers lie exactly along
    // the screen: right is the view direction crossed with the up vector
    const side = elevation > 0 ? 1 : -1;
    const length = Math.hypot(up[0], up[1]);
    xRight = (side * up[1]) / length;
    xUp = up[0] / length;
    yRight = (-side * up[0]) / length;
    yUp = up[1] / length;
  }
  const viewAlignment = [inPlaneLabelAlignment(xRight, xUp), inPlaneLabelAlignment(yRight, yUp), 1];
  const lineSets: AxesLineSet[] = [];
  const segments = (
    part: number,
    data: number[],
    stroke: string,
    width: number,
    dash: number[]
  ): DrawPrimitive | null => {
    if (data.length < 6) return null;
    lineSets.push({ part, data, color: stroke, width, dash });
    const points: number[] = [];
    for (let k = 0; k + 2 < data.length; k += 3) {
      const point = dataToPage(data[k], data[k + 1], data[k + 2]);
      points.push(point[0], point[1]);
    }
    return {
      kind: 'segments',
      count: points.length / 2,
      pointsB64: pointsBlob(points),
      stroke,
      width: Math.max(1.0, width),
      ...(dash.length ? { dash } : {}),
    };
  };
  const kept = (items: (DrawPrimitive | null)[]): DrawPrimitive[] =>
    items.filter((item): item is DrawPrimitive => item !== null);

  // Background: the silhouette of the data box.
  const background: DrawPrimitive[] = [];
  if (decorations.background) {
    const corners: Point[] = [];
    for (const x of [limits[0], limits[1]]) {
      for (const y of [limits[2], limits[3]]) {
        for (const z of [limits[4], limits[5]]) {
          const pixel = toPixels(x, y, z);
          if (Number.isFinite(pixel[0]) && Number.isFinite(pixel[1])) corners.push(pixel);
        }
      }
    }
    const hull = convexHull(corners).map(toPage);
    for (let k = 1; k + 1 < hull.length; k++) {
      background.push({
        kind: 'polygon',
        count: 3,
        pointsB64: pointsBlob([...hull[0], ...hull[k], ...hull[k + 1]]),
        fill: decorations.background,
      });
    }
  }
  parts.set(AXES_PART.background, background);

  // Grid lines lie on the three back faces of the box.
  // A perspective camera looking straight down sees the walls an azimuth a little past 0
  // shows at the back: X low and Y high; looking straight up, X low and Y low.
  const gridTie = 1e-9 * Math.max(Math.abs(model[2]), Math.abs(model[6]), Math.abs(model[10]));
  const topPerspective =
    camera.perspective &&
    model[10] !== 0 &&
    Math.abs(model[2]) <= gridTie &&
    Math.abs(model[6]) <= gridTie;
  const gridOf = (axis: number, t: number, out: number[]) => {
    const [l0, l1, l2, l3, l4, l5] = limits;
    const m2 = topPerspective ? 1 : model[2];
    const m6 = topPerspective ? -Math.sign(model[10]) : model[6];
    const m10 = model[10];
    if (axis === 0) {
      if (m10 > 0) out.push(t, l2, l4, t, l3, l4);
      else if (m10 < 0) out.push(t, l2, l5, t, l3, l5);
      if (m6 > 0) out.push(t, l2, l4, t, l2, l5);
      else if (m6 < 0) out.push(t, l3, l4, t, l3, l5);
    } else if (axis === 1) {
      if (m10 > 0) out.push(l0, t, l4, l1, t, l4);
      else if (m10 < 0) out.push(l0, t, l5, l1, t, l5);
      if (m2 > 0) out.push(l0, t, l4, l0, t, l5);
      else if (m2 < 0) out.push(l1, t, l4, l1, t, l5);
    } else {
      if (m6 > 0) out.push(l0, l2, t, l1, l2, t);
      else if (m6 < 0) out.push(l0, l3, t, l1, l3, t);
      if (m2 > 0) out.push(l0, l2, t, l0, l3, t);
      else if (m2 < 0) out.push(l1, l2, t, l1, l3, t);
    }
  };
  const major: number[] = [];
  const minor: number[] = [];
  decorations.rulers.forEach((ruler, axis) => {
    if (!visible[axis]) return;
    if (ruler.grid) ruler.ticks.forEach((tick) => gridOf(axis, tick, major));
    if (ruler.minorGrid) ruler.minorTicks.forEach((tick) => gridOf(axis, tick, minor));
  });
  parts.set(
    AXES_PART.grid,
    kept([
      segments(
        AXES_PART.grid,
        major,
        decorations.gridColor,
        decorations.gridLineWidth,
        decorations.gridDash
      ),
      segments(
        AXES_PART.grid,
        minor,
        decorations.minorGridColor,
        decorations.minorGridLineWidth,
        decorations.minorGridDash
      ),
    ])
  );

  // Box edges, then the three ruler lines.
  const lines: (DrawPrimitive | null)[] = [];
  const colors = decorations.rulers.map((ruler) => ruler.color);
  if (decorations.box) {
    const [l0, l1, l2, l3, l4, l5] = limits;
    const xBack = model[2] > 0 ? l0 : l1;
    const yBack = model[6] > 0 ? l2 : l3;
    const zBack = model[10] > 0 ? l4 : l5;
    const boxEdges: [number[], number][] = [
      [[l0, l2, zBack, l1, l2, zBack], 0],
      [[l0, l3, zBack, l1, l3, zBack], 0],
      [[l0, yBack, l4, l1, yBack, l4], 0],
      [[l0, yBack, l5, l1, yBack, l5], 0],
      [[l0, l2, zBack, l0, l3, zBack], 1],
      [[l1, l2, zBack, l1, l3, zBack], 1],
      [[xBack, l2, l4, xBack, l3, l4], 1],
      [[xBack, l2, l5, xBack, l3, l5], 1],
      [[xBack, l2, l4, xBack, l2, l5], 2],
      [[xBack, l3, l4, xBack, l3, l5], 2],
      [[l0, yBack, l4, l0, yBack, l5], 2],
      [[l1, yBack, l4, l1, yBack, l5], 2],
    ];
    if (decorations.boxFull) {
      const xFront = xBack === l0 ? l1 : l0;
      const yFront = yBack === l2 ? l3 : l2;
      const zFront = zBack === l4 ? l5 : l4;
      boxEdges.push([[l0, yFront, zFront, l1, yFront, zFront], 0]);
      boxEdges.push([[xFront, l2, zFront, xFront, l3, zFront], 1]);
      boxEdges.push([[xFront, yFront, l4, xFront, yFront, l5], 2]);
    }
    const unique: [number[], number][] = [];
    for (const edge of boxEdges) {
      const [a] = edge;
      const same = unique.some(([b]) => {
        const forward = a.every((value, k) => value === b[k]);
        const backward = a.every((value, k) => value === b[(k + 3) % 6]);
        return forward || backward;
      });
      if (!same) unique.push(edge);
    }
    for (let axis = 0; axis < 3; axis++) {
      const data = unique.filter(([, owner]) => owner === axis).flatMap(([edge]) => edge);
      lines.push(segments(AXES_PART.lines, data, colors[axis], decorations.lineWidth, []));
    }
  }
  const rulerLines: number[][] = [
    [limits[0], edges.x1[1], edges.x1[2], limits[1], edges.x1[1], edges.x1[2]],
    [edges.y1[0], limits[2], edges.y1[2], edges.y1[0], limits[3], edges.y1[2]],
    [edges.z1[0], edges.z1[1], limits[4], edges.z1[0], edges.z1[1], limits[5]],
  ];
  for (let axis = 0; axis < 3; axis++) {
    if (visible[axis]) {
      lines.push(
        segments(AXES_PART.lines, rulerLines[axis], colors[axis], decorations.lineWidth, [])
      );
    }
  }
  parts.set(AXES_PART.lines, kept(lines));

  // Tick marks and tick labels of each ruler.
  // A share of the longest of the projected axis lines, not of the axes rectangle, kept
  // fractional: the tick labels and the labels follow it.
  const corner = toPixels(limits[0], limits[2], limits[4]);
  const longest = Math.max(
    ...[
      toPixels(limits[1], limits[2], limits[4]),
      toPixels(limits[0], limits[3], limits[4]),
      toPixels(limits[0], limits[2], limits[5]),
    ].map((end) => Math.hypot(end[0] - corner[0], end[1] - corner[1]))
  );
  const tickLength = Math.max(1, longest * decorations.tickLength[1]);
  const fontPixels = decorations.fontSize;
  // The gaps of the rulers grow by up to two points from 8 to 10 points.
  const gapGrowth = (Math.min(Math.max((fontPixels * 72) / 96 - 8, 0), 2) * 96) / 72;
  const tickLabelGap = TICK_LABEL_GAP_EM * fontPixels + gapGrowth;
  // A view along a data axis draws its rulers as 2-D ones: their ticks point into the box,
  // unless the box is turned on the screen.
  const farEnds = [
    toPixels(limits[1], limits[2], limits[4]),
    toPixels(limits[0], limits[3], limits[4]),
    toPixels(limits[0], limits[2], limits[5]),
  ].map((end) => [end[0] - corner[0], end[1] - corner[1]]);
  const edgeOn =
    farEnds.some(([dx, dy]) => Math.hypot(dx, dy) <= EDGE_ON_PIXEL_LENGTH) &&
    farEnds.every(([dx, dy]) => {
      if (Math.hypot(dx, dy) <= EDGE_ON_PIXEL_LENGTH) return true;
      const degrees = (Math.atan2(Math.abs(dy), Math.abs(dx)) * 180) / Math.PI;
      return Math.min(degrees, 90 - degrees) <= SCREEN_ALIGNED_EDGE_DEGREES;
    });
  const tickDirection = edgeOn
    ? 1
    : decorations.tickDirection === 0
      ? -1
      : decorations.tickDirection;
  const rulerEdges: [Triple, Triple, Triple][] = [
    [
      [0, edges.x1[1], edges.x1[2]],
      [0, edges.x2[1], edges.x2[2]],
      [1, 0, 0],
    ],
    [
      [edges.y1[0], 0, edges.y1[2]],
      [edges.y2[0], 0, edges.y2[2]],
      [0, 1, 0],
    ],
    [
      [edges.z1[0], edges.z1[1], 0],
      [edges.z2[0], edges.z2[1], 0],
      [0, 0, 1],
    ],
  ];
  decorations.rulers.forEach((ruler, axis) => {
    const part = AXES_PART.ticksX + axis;
    const primitives: DrawPrimitive[] = [];
    parts.set(part, primitives);
    if (!visible[axis]) return;
    const [p1, p2, unit] = rulerEdges[axis];
    const along = (t: number, base: Triple): Point =>
      toPixels(t * unit[0] + base[0], t * unit[1] + base[1], t * unit[2] + base[2]);
    const low = limits[2 * axis];
    const high = limits[2 * axis + 1];
    const start = along(low, p1);
    const opposite = along(low, p2);
    let delx = opposite[0] - start[0];
    let dely = opposite[1] - start[1];
    let norm = Math.sqrt(delx * delx + dely * dely);
    if (norm <= EDGE_ON_PIXEL_LENGTH) {
      norm = 0;
      // Edge-on view: push the labels along the screen normal of the axis itself.
      const end = along(high, p1);
      let axisdx = end[0] - start[0];
      let axisdy = end[1] - start[1];
      const length = Math.sqrt(axisdx * axisdx + axisdy * axisdy);
      if (length > EDGE_ON_PIXEL_LENGTH) {
        axisdx /= length;
        axisdy /= length;
        delx = axisdy;
        dely = -axisdx;
        if (dely < 0.0) {
          delx = -delx;
          dely = -dely;
        }
        norm = 1.0;
      }
    }
    if (!(norm > 0)) return;
    delx /= norm;
    dely /= norm;
    // Ticks running almost along their ruler put their labels across it: centred under (or
    // over) the tick, off the ruler by the label gap.
    const rulerStart = along(low, p1);
    const rulerEnd = along(high, p1);
    const rulerLength = Math.hypot(rulerEnd[0] - rulerStart[0], rulerEnd[1] - rulerStart[1]);
    let labelsAcross = false;
    let acrossX = 0;
    let acrossY = 0;
    if (rulerLength > EDGE_ON_PIXEL_LENGTH) {
      const rdx = (rulerEnd[0] - rulerStart[0]) / rulerLength;
      const rdy = (rulerEnd[1] - rulerStart[1]) / rulerLength;
      if (Math.abs(rdx * delx + rdy * dely) > Math.cos((ACROSS_TICK_LABEL_ANGLE * Math.PI) / 180)) {
        labelsAcross = true;
        acrossX = -rdy;
        acrossY = rdx;
        if (acrossY > 0 !== -dely > 0) {
          acrossX = -acrossX;
          acrossY = -acrossY;
        }
      }
    }
    // A ruler lying flatter than 45 degrees hangs its tick labels under or over their ticks,
    // never level with them; across the ruler, a label reaches out on the side its tick points.
    const labelDx = labelsAcross ? (-delx >= 0 ? 1 : -1) : -delx;
    let labelDy = labelsAcross ? (acrossY >= 0 ? 1 : -1) : -dely;
    if (!labelsAcross) {
      const flatTicks = Math.tan((FLAT_TICK_LABEL_ANGLE * Math.PI) / 180);
      if (Math.abs(rulerEnd[0] - rulerStart[0]) < Math.abs(rulerEnd[1] - rulerStart[1])) {
        // The upright z ruler centres its tick labels on the ends of the ticks.
        if (axis === 2) labelDy = 0;
      } else if (Math.abs(labelDy) < Math.abs(labelDx) * flatTicks) {
        labelDy = (labelDy > 0 ? 1 : -1) * Math.abs(labelDx) * flatTicks;
      }
    }
    const marks: number[] = [];
    const pushMark = (a: Point, b: Point) => {
      const pa = toPage(a);
      const pb = toPage(b);
      marks.push(pa[0], pa[1], pb[0], pb[1]);
    };
    for (const t of ruler.minorTick ? ruler.minorTicks : []) {
      const a = along(t, p1);
      pushMark(a, [
        delx * tickLength * tickDirection * 0.6 + a[0],
        dely * tickLength * tickDirection * 0.6 + a[1],
      ]);
    }
    const texts: DrawPrimitive[] = [];
    ruler.ticks.forEach((t, index) => {
      const a = along(t, p1);
      const b: Point = [
        delx * tickLength * tickDirection + a[0],
        dely * tickLength * tickDirection + a[1],
      ];
      pushMark(a, b);
      if (!ruler.labels.length) return;
      let anchor: Point;
      if (labelsAcross) {
        const off = tickLabelGap + (tickDirection > 0 ? 0 : tickLength);
        anchor = [acrossX * off + a[0], acrossY * off + a[1]];
      } else {
        const from = tickDirection > 0 ? a : b;
        anchor = [-delx * tickLabelGap + from[0], -dely * tickLabelGap + from[1]];
      }
      const which = index % ruler.labels.length;
      const rotation = ruler.labelRotation;
      const [xalign, yalign] = labelAlignment(labelDx, labelDy, rotation);
      // The page aligns the text horizontally; the baseline offset is the engine's.
      // The engine aligns a text by its line box, the ascent and descent of its font.
      const height = (decorations.fontAscent ?? 0) + decorations.fontDescent;
      const ydelta =
        (yalign === 1 ? -height / 2.0 : yalign === 2 ? -height : 0.0) + decorations.fontDescent;
      const cos = Math.cos((rotation * Math.PI) / 180.0);
      const sin = Math.sin((rotation * Math.PI) / 180.0);
      const position = toPage([anchor[0] - ydelta * sin, anchor[1] + ydelta * cos]);
      texts.push({
        kind: 'text',
        x: position[0],
        y: position[1],
        text: ruler.labels[which],
        align: xalign === 0 ? 'left' : xalign === 1 ? 'center' : 'right',
        color: ruler.color,
        size: decorations.fontSize,
        rotation,
        ...(decorations.fontFamily !== 'sans-serif' ? { font: decorations.fontFamily } : {}),
        ...(decorations.fontBold ? { bold: true } : {}),
        ...(decorations.fontItalic ? { italic: true } : {}),
      });
    });
    if (marks.length >= 4) {
      primitives.push({
        kind: 'segments',
        count: marks.length / 2,
        pointsB64: pointsBlob(marks),
        stroke: ruler.color,
        width: Math.max(1.0, decorations.lineWidth),
      });
    }
    primitives.push(...texts);
    if (!ruler.hasLabel || !ruler.labelPlain) return;
    // The axis label sits past the widest tick label, on the side the ticks point to.
    const maxWidth = Math.max(0, ...ruler.labelWidths.map((value) => Math.round(value)));
    const maxHeight = Math.max(0, ...ruler.labelHeights.map((value) => Math.round(value)));
    const mean = (low + high) / 2.0;
    const middle = along(mean, p1);
    const tip: Point = [
      delx * tickLength * tickDirection + middle[0],
      dely * tickLength * tickDirection + middle[1],
    ];
    const from = tickDirection > 0 ? middle : tip;
    const x3 = -delx * tickLabelGap + from[0];
    const y3 = -dely * tickLabelGap + from[1];
    const reach = Math.min(
      delx !== 0 ? Math.abs(maxWidth / delx) : 1e10,
      dely !== 0 ? Math.abs(maxHeight / dely) : 1e10
    );
    const center = toPixels(
      mean * unit[0] + (p1[0] + p2[0]) / 2.0,
      mean * unit[1] + (p1[1] + p2[1]) / 2.0,
      mean * unit[2] + (p1[2] + p2[2]) / 2.0
    );
    const angle2 = (Math.atan2(y3 - center[1], x3 - center[0]) * 180.0) / Math.PI;
    const alignment = ruler.labelHorizontalAuto
      ? viewAlignment[axis]
      : ruler.labelHorizontalAlignment;
    let xl = x3 - reach * delx;
    let yl = y3 - reach * dely;
    // A fixed gap past the tick labels, away from the middle of the box face.
    const away = Math.hypot(x3 - center[0], y3 - center[1]);
    if (away > EDGE_ON_PIXEL_LENGTH) {
      xl += ((x3 - center[0]) / away) * XY_LABEL_GAP_3D;
      yl += ((y3 - center[1]) / away) * XY_LABEL_GAP_3D;
    }
    if (axis === 2) {
      // The label of the vertical ruler stays level with its middle, past its widest tick
      // label as if the ticks were level.
      const widest = Math.max(0, ...ruler.labelWidths);
      const side = x3 < middle[0] ? -1 : 1;
      let edge = middle;
      if (camera.perspective) {
        // in perspective the ruler leans: the label keeps its distance from the outer end
        // of the ruler, level with the middle of the ruler drawn
        const start = along(low, p1);
        const end = along(high, p1);
        const outer = side < 0 ? Math.min(start[0], end[0]) : Math.max(start[0], end[0]);
        edge = [outer, (start[1] + end[1]) / 2];
      }
      xl =
        edge[0] +
        side *
          (Math.hypot(x3 - middle[0], y3 - middle[1]) +
            widest +
            (Z_LABEL_GAP_POINTS_3D * 96) / 72 +
            gapGrowth);
      yl = edge[1];
    } else if (alignment !== 1) {
      // A flat label aligned to a side hangs from the ruler point a quarter of its drawn
      // length from its lower end (a perspective does not keep it at a quarter of the
      // limits), moved sideways by the tick and the tick labels, down by the tick.
      const side = alignment === 0 ? 1 : -1;
      const minLow = rulerStart[1] <= rulerEnd[1] + EDGE_ON_PIXEL_LENGTH;
      const start = minLow ? rulerStart : rulerEnd;
      const finish = minLow ? rulerEnd : rulerStart;
      const share = 0.5 - XY_LABEL_ALONG_3D;
      const hang = [
        start[0] + share * (finish[0] - start[0]),
        start[1] + share * (finish[1] - start[1]),
      ];
      xl = hang[0] + side * (tickLength + maxWidth + XY_LABEL_SIDE_EM_3D * fontPixels);
      yl = hang[1] - (tickLength + XY_LABEL_DROP_EM_3D * fontPixels - XY_LABEL_DROP_BASE_3D);
    } else if (viewAlignment[axis] === 1) {
      // An upright label keeps its distance from the side of the box as drawn, which a
      // perspective puts past a ruler on the far face.
      let left = Infinity;
      let right = -Infinity;
      for (let corner = 0; corner < 8; corner++) {
        const [px] = toPixels(
          limits[corner & 1],
          limits[2 + ((corner >> 1) & 1)],
          limits[4 + (corner >> 2)]
        );
        left = Math.min(left, px);
        right = Math.max(right, px);
      }
      if (Number.isFinite(left) && Number.isFinite(right)) {
        xl += (middle[0] > (left + right) / 2 ? right : left) - middle[0];
      }
    }
    // The engine keeps the position in units of the outer box, then paints from whole pixels.
    const outer = decorations.outerPosition;
    const xnorm = (xl - outer[0]) / outer[2];
    const ynorm = (yl - outer[1]) / outer[3];
    const anchorX = Math.trunc(Math.trunc(outer[0]) + xnorm * Math.trunc(outer[2]));
    const anchorY = Math.trunc(Math.trunc(outer[1]) + ynorm * Math.trunc(outer[3]));
    // the x and y labels stay level, or upright once their ruler is nearly vertical on the
    // screen, as the engine turns them; the z label reads upwards
    const rotation = axis === 2 ? 90 : viewAlignment[axis] === 1 ? 90 : 0;
    // an upright x or y label faces its ruler: its top on the right side of the box
    const boxCenter = toPixels(
      (limits[0] + limits[1]) / 2,
      (limits[2] + limits[3]) / 2,
      (limits[4] + limits[5]) / 2
    );
    const anchoredAtTop =
      Math.abs(rotation) !== 90 ? angle2 < 0 : axis !== 2 && middle[0] > boxCenter[0];
    const ydelta =
      (anchoredAtTop ? -((ruler.labelAscent ?? 0) + ruler.labelDescent) : 0.0) + ruler.labelDescent;
    const cos = Math.cos((rotation * Math.PI) / 180.0);
    const sin = Math.sin((rotation * Math.PI) / 180.0);
    const position = toPage([anchorX - ydelta * sin, anchorY + ydelta * cos]);
    labels.set(AXES_PART.labelX + axis, {
      x: position[0],
      y: position[1],
      rotation,
      align: ALIGNMENTS[alignment] ?? 'center',
    });
  });
  return { parts, lineSets, labels };
}
//=============================================================================
