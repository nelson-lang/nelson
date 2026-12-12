//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { readFileSync } from 'node:fs';
import { resolve } from 'node:path';
import { describe, expect, it } from 'vitest';
import { projectToPixels, solveAxesProjection } from '../../src/panels/axesCamera';
import { linkedAxesLimits, viewFigureLocally } from '../../src/panels/figureLocalView';
import type {
  DrawPrimitive,
  FigureAxesCamera,
  FigureDisplayListResult,
  FigureSurfaceGrid,
  FigureWebGlMesh,
} from '../../src/rpc/types';
//=============================================================================
interface CameraCase {
  scene: string;
  view: [number, number];
  camera: FigureAxesCamera;
  gridModel: number[];
  gridProjection: number[];
  gridViewport: number[];
}
const cases: CameraCase[] = JSON.parse(
  readFileSync(resolve(process.cwd(), 'tests/fixtures/axesCamera.json'), 'utf8')
);
const painted = cases.find((entry) => entry.scene === 'equal') as CameraCase;
const turned = cases.find(
  (entry) => entry.scene === 'equal' && entry.view[0] === 120
) as CameraCase;
//=============================================================================
const grid = (model: number[]): FigureSurfaceGrid =>
  ({
    id: 7,
    model,
    projection: painted.gridProjection,
    viewport: painted.gridViewport,
  } as unknown as FigureSurfaceGrid);
const mesh = (model: number[]): FigureWebGlMesh =>
  ({
    id: 0,
    revision: '1',
    model,
    projection: painted.gridProjection,
    viewport: painted.gridViewport,
  } as unknown as FigureWebGlMesh);
const identity = [1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1];
const frame = (): FigureDisplayListResult =>
  ({
    width: 560,
    height: 420,
    primitives: [],
    axesCameras: [
      { ...painted.camera, handle: 1, meshMark: 0, gridMark: 0 },
      { ...painted.camera, handle: 2, meshMark: 1, gridMark: 1 },
    ],
    surfaceGrids: [grid(painted.gridModel), grid(painted.gridModel)],
    webglMeshes: [mesh(painted.gridModel), mesh(identity)],
    rotatableAxes: [
      { handle: 1, rect: [0, 0, 1, 1], view: painted.view },
      { handle: 2, rect: [0, 0, 1, 1], view: painted.view },
    ],
  } as unknown as FigureDisplayListResult);
//=============================================================================
// Decoration primitives of the engine for two views of one scene with steady limits.
interface DecorationCase {
  scene: string;
  view: [number, number];
  camera: FigureAxesCamera;
  parts: { part: number; kind: string; points?: number[]; x?: number; y?: number }[];
}
const decorated: DecorationCase[] = JSON.parse(
  readFileSync(resolve(process.cwd(), 'tests/fixtures/axesDecorations.json'), 'utf8')
).filter((entry: DecorationCase) => entry.scene === 'equal');
const pointsOf = (primitive: DrawPrimitive): number[] => {
  const blob = (primitive as { pointsB64?: Uint8Array }).pointsB64;
  return blob instanceof Uint8Array
    ? Array.from(new Float32Array(blob.buffer, blob.byteOffset, blob.byteLength / 4))
    : [];
};
//=============================================================================
describe('viewFigureLocally', () => {
  it('lays the decorations of the turned axes out again and keeps the rest in place', () => {
    const [from, to] = decorated;
    const handle = from.camera.handle;
    const child: DrawPrimitive = { kind: 'rect', x: 1, y: 2, w: 3, h: 4, fill: 'red' };
    const primitives = [
      { kind: 'clip', x: 0, y: 0, w: 560, h: 420 },
      ...from.parts.map((primitive) => ({
        ...primitive,
        axes: handle,
        ...(primitive.points
          ? { pointsB64: new Uint8Array(new Float32Array(primitive.points).buffer) }
          : {}),
      })),
      { ...child, axes: handle, part: 11 },
    ] as DrawPrimitive[];
    const base = {
      width: 560,
      height: 420,
      primitives,
      axesCameras: [from.camera],
    } as unknown as FigureDisplayListResult;
    const shown = viewFigureLocally(base, {
      axesHandle: handle,
      azimuth: to.view[0],
      elevation: to.view[1],
    }) as FigureDisplayListResult;
    expect(shown.primitives[0]).toBe(primitives[0]);
    expect(shown.primitives[shown.primitives.length - 1]).toBe(primitives[primitives.length - 1]);
    // Tick values stay the ones the engine last computed: each part keeps its count.
    for (let part = 1; part <= 6; part++) {
      const before = from.parts.filter((primitive) => primitive.part === part);
      const page = shown.primitives.filter((primitive) => primitive.part === part);
      expect(page.length, `part ${part}`).toBe(before.length);
    }
    // The box and ruler lines only depend on the limits: they land where the engine
    // draws them for that view.
    const pageLines = shown.primitives.filter((primitive) => primitive.part === 3).map(pointsOf);
    for (const engine of to.parts.filter((primitive) => primitive.part === 3)) {
      const points = engine.points ?? [];
      const nearest = Math.min(
        ...pageLines
          .filter((candidate) => candidate.length === points.length)
          .map((candidate) => Math.max(...candidate.map((v, k) => Math.abs(v - points[k]))))
      );
      expect(nearest).toBeLessThan(0.5);
    }
    // The axis label keeps its text and turns with its axis.
    const engineLabel = to.parts.find((primitive) => primitive.part === 8) as { rotation: number };
    const pageLabel = shown.primitives.find((primitive) => primitive.part === 8) as {
      text: string;
      rotation: number;
    };
    expect(pageLabel.text).toBe('y');
    expect(Math.abs(pageLabel.rotation - engineLabel.rotation)).toBeLessThan(1e-6);
  });

  it('moves the surfaces of the turned axes to the transform the engine would reach', () => {
    const base = frame();
    const shown = viewFigureLocally(base, {
      axesHandle: 1,
      azimuth: turned.view[0],
      elevation: turned.view[1],
    }) as FigureDisplayListResult;
    const moved = shown.surfaceGrids?.[0] as FigureSurfaceGrid;
    for (let k = 0; k < 16; k++) {
      expect(Math.abs(moved.model[k] - turned.gridModel[k])).toBeLessThan(1e-6);
      expect(Math.abs(moved.projection[k] - turned.gridProjection[k])).toBeLessThan(1e-9);
    }
    expect(moved.viewport).toEqual(turned.gridViewport);
    expect(shown.webglMeshes?.[0].model).not.toEqual(base.webglMeshes?.[0].model);
    expect(shown.rotatableAxes?.[0].view).toEqual(turned.view);
  });

  it('leaves the other axes and the painted frame untouched', () => {
    const base = frame();
    const shown = viewFigureLocally(base, {
      axesHandle: 1,
      azimuth: 10,
      elevation: 20,
    }) as FigureDisplayListResult;
    expect(shown.surfaceGrids?.[1]).toBe(base.surfaceGrids?.[1]);
    expect(shown.webglMeshes?.[1]).toBe(base.webglMeshes?.[1]);
    expect(shown.rotatableAxes?.[1].view).toEqual(painted.view);
    expect(base.surfaceGrids?.[0].model).toEqual(painted.gridModel);
    expect(shown.axesCameras?.[1]).toBe(base.axesCameras?.[1]);
    // The camera of the turned axes now describes the frame as shown.
    expect(shown.axesCameras?.[0].view).toEqual([10, 20]);
    expect(base.axesCameras?.[0].view).toEqual(painted.camera.view);
  });

  it('moves the axes linked to the panned one in the limits they share', () => {
    const limits = painted.camera.limits.slice();
    const span = limits[1] - limits[0];
    limits[0] += span / 4;
    limits[1] += span / 4;
    const unlinked = viewFigureLocally(frame(), {
      axesHandle: 1,
      azimuth: painted.view[0],
      elevation: painted.view[1],
      camera: { limits },
    }) as FigureDisplayListResult;
    const base = frame();
    base.rotatableAxes![0].linked = [{ handle: 2, dimensions: 'x' }];
    const shown = viewFigureLocally(base, {
      axesHandle: 1,
      azimuth: painted.view[0],
      elevation: painted.view[1],
      camera: { limits },
    }) as FigureDisplayListResult;
    expect(unlinked.surfaceGrids?.[1].model).toEqual(painted.gridModel);
    // the linked axes takes the same x limits: its surface moves as the first one
    expect(shown.surfaceGrids?.[1].model).not.toEqual(painted.gridModel);
    expect(shown.surfaceGrids?.[1].model).toEqual(shown.surfaceGrids?.[0].model);
  });

  it('copies only the shared dimensions with the same scale', () => {
    const source = { ...painted.camera, limits: [0, 1, 0, 1, 0, 1] };
    const target = { ...painted.camera, limits: [5, 6, 7, 8, 9, 10] };
    expect(linkedAxesLimits(source, target, [2, 3, 4, 5, 6, 7], 'xz')).toEqual([2, 3, 7, 8, 6, 7]);
    expect(linkedAxesLimits(source, target, [5, 6, 4, 5, 6, 7], 'x')).toBeNull();
    const logX = { ...target, logScale: [true, false, false] };
    expect(linkedAxesLimits(source, logX, [2, 3, 4, 5, 6, 7], 'x')).toBeNull();
  });

  it('carries the curves, markers and texts of a 3-D axes to the new view', () => {
    for (const scene of ['equal', 'perspective']) {
      const from = cases.find((entry) => entry.scene === scene) as CameraCase;
      const camera = from.camera;
      const limits = camera.limits;
      // Data points inside the box, and where the engine frame put them on the page.
      const data = [0.1, 0.35, 0.6, 0.9].map((t) => [
        limits[0] + t * (limits[1] - limits[0]),
        limits[2] + (1 - t) * (limits[3] - limits[2]),
        limits[4] + t * t * (limits[5] - limits[4]),
      ]);
      // Bottom-origin frame pixels flip about the frame height, as the engine maps them.
      const toPage = (pixel: number[]): [number, number] => [
        pixel[0] + camera.offset[0],
        camera.frame[1] - pixel[1] + (camera.offset[2] ?? 0),
      ];
      const frameViewport = [
        camera.viewport[0] - camera.offset[0],
        camera.viewport[1] - camera.offset[1],
        camera.viewport[2],
        camera.viewport[3],
      ];
      const paintedPixels = data.map((point) =>
        projectToPixels(
          camera.model,
          camera.projection,
          frameViewport,
          point[0],
          point[1],
          point[2]
        )
      );
      const pagePoints = paintedPixels.map(toPage);
      const depths = paintedPixels.map((pixel) => pixel[2]);
      const blob = (values: number[]) => new Uint8Array(new Float32Array(values).buffer);
      const markers = new Uint8Array(data.length * 20);
      const markerView = new DataView(markers.buffer);
      pagePoints.forEach((point, k) => {
        markerView.setFloat32(k * 20, point[0], true);
        markerView.setFloat32(k * 20 + 4, point[1], true);
        markerView.setFloat32(k * 20 + 8, 3, true);
      });
      const child = { axes: camera.handle, part: 11 };
      const primitives = [
        {
          ...child,
          kind: 'polyline',
          count: data.length,
          pointsB64: blob(pagePoints.flat()),
          depthsB64: blob(depths),
          stroke: 'red',
          width: 1,
        },
        {
          ...child,
          kind: 'points',
          shape: 1,
          hasFace: true,
          hasEdge: false,
          edgeWidth: 1,
          count: data.length,
          data: markers,
          depthsB64: blob(depths),
        },
        {
          ...child,
          kind: 'line',
          x1: pagePoints[0][0],
          y1: pagePoints[0][1],
          x2: pagePoints[3][0],
          y2: pagePoints[3][1],
          depths: [depths[0], depths[3]],
          stroke: 'red',
          width: 1,
        },
        {
          ...child,
          kind: 'text',
          x: pagePoints[1][0] + 5,
          y: pagePoints[1][1] - 7,
          anchor: [pagePoints[1][0], pagePoints[1][1], depths[1]],
          text: 'label',
          align: 'left',
          color: 'black',
          size: 12,
        },
        // No depth: it stays where the engine drew it.
        { ...child, kind: 'rect', x: 1, y: 2, w: 3, h: 4, fill: 'red' },
      ] as DrawPrimitive[];
      const base = {
        width: 560,
        height: 420,
        primitives,
        axesCameras: [camera],
      } as unknown as FigureDisplayListResult;
      const shown = viewFigureLocally(base, {
        axesHandle: camera.handle,
        azimuth: 70,
        elevation: 15,
      }) as FigureDisplayListResult;
      const solved = solveAxesProjection(camera, 70, 15);
      const expected = data.map((point) =>
        toPage(
          projectToPixels(
            solved.model,
            solved.projection,
            solved.frameViewport,
            point[0],
            point[1],
            point[2]
          )
        )
      );
      const [curve, batch, line, text, plain] = shown.primitives;
      const close = (value: number, wanted: number) =>
        expect(Math.abs(value - wanted), scene).toBeLessThan(0.05);
      pointsOf(curve).forEach((value, k) => close(value, expected[Math.floor(k / 2)][k % 2]));
      const moved = new DataView((batch as { data: Uint8Array }).data.buffer);
      expected.forEach((point, k) => {
        close(moved.getFloat32(k * 20, true), point[0]);
        close(moved.getFloat32(k * 20 + 4, true), point[1]);
        expect(moved.getFloat32(k * 20 + 8, true)).toBe(3);
      });
      const segment = line as { x1: number; y1: number; x2: number; y2: number };
      close(segment.x1, expected[0][0]);
      close(segment.y2, expected[3][1]);
      const label = text as { x: number; y: number };
      close(label.x, expected[1][0] + 5);
      close(label.y, expected[1][1] - 7);
      expect(plain).toBe(primitives[4]);
      // The painted frame is left as it was.
      expect(pointsOf(primitives[0])[0]).toBeCloseTo(pagePoints[0][0], 3);
    }
  });

  it('returns the painted frame for its own view and null for an unknown axes', () => {
    const base = frame();
    expect(
      viewFigureLocally(base, {
        axesHandle: 1,
        azimuth: painted.view[0],
        elevation: painted.view[1],
      })
    ).toBe(base);
    expect(viewFigureLocally(base, { axesHandle: 99, azimuth: 0, elevation: 0 })).toBeNull();
  });
});
//=============================================================================
