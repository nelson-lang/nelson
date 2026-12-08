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
import { projectToPixels } from '../../src/panels/axesCamera';
import { figureFlatLayers } from '../../src/panels/figureCanvasPainter';
import {
  composeFigureGpuLayers,
  figureGpuAxes,
  planFigureScene,
  splitDepthLines,
} from '../../src/panels/figureGpuScene';
import type { DrawPrimitive, FigureAxesCamera } from '../../src/rpc/types';
//=============================================================================
interface DecorationCase {
  scene: string;
  camera: FigureAxesCamera;
  parts: { part: number; kind: string; points?: number[] }[];
}
const scene = (
  JSON.parse(
    readFileSync(resolve(process.cwd(), 'tests/fixtures/axesDecorations.json'), 'utf8')
  ) as DecorationCase[]
).find((entry) => entry.scene === 'boxfull') as DecorationCase;
const camera: FigureAxesCamera = { ...scene.camera, flat: false, meshMark: 0, gridMark: 0 };
const handle = camera.handle;
//=============================================================================
const enginePrimitives = (): DrawPrimitive[] =>
  scene.parts.map(
    (primitive) =>
      ({
        ...primitive,
        axes: handle,
        ...(primitive.points
          ? { pointsB64: new Uint8Array(new Float32Array(primitive.points).buffer) }
          : {}),
      } as unknown as DrawPrimitive)
  );
const background: DrawPrimitive = { kind: 'rect', x: 0, y: 0, w: 560, h: 420, fill: 'white' };
const legend: DrawPrimitive = { kind: 'rect', x: 400, y: 20, w: 100, h: 40, fill: 'white' };
const legendText = {
  kind: 'text',
  x: 410,
  y: 40,
  text: 'data',
  align: 'left',
  color: 'black',
  size: 12,
} as DrawPrimitive;
const clip: DrawPrimitive = { kind: 'clip', x: 72, y: 31, w: 434, h: 342 };
//=============================================================================
describe('figureGpuAxes', () => {
  it('names the axes that own a mesh or a grid', () => {
    const cameras = [
      { ...camera, handle: 1, meshMark: 0, gridMark: 0 },
      { ...camera, handle: 2, meshMark: 0, gridMark: 1 },
      { ...camera, handle: 3, meshMark: 2, gridMark: 1 },
    ];
    expect([...figureGpuAxes(cameras, 2, 1)]).toEqual([1, 2]);
    expect([...figureGpuAxes(cameras, 3, 1)]).toEqual([1, 2, 3]);
    expect(figureGpuAxes(undefined, 4, 4).size).toBe(0);
  });
});
//=============================================================================
describe('composeFigureGpuLayers', () => {
  it('keeps the background under the scene and what follows the data over it', () => {
    const primitives = [background, clip, ...enginePrimitives(), legend, legendText];
    const layers = composeFigureGpuLayers(primitives, [camera], new Set([handle]));
    expect(layers.under).toContain(background);
    expect(layers.under.some((primitive) => primitive.part === 1)).toBe(true);
    // Ticks, labels and anything painted after the axes cover the scene.
    expect(layers.over).toContain(legend);
    expect(layers.over).toContain(legendText);
    expect(layers.over.some((primitive) => primitive.part === 4)).toBe(true);
    expect(layers.under.some((primitive) => (primitive.part ?? 0) >= 4)).toBe(false);
    // Clip brackets reach both layers.
    expect(layers.under).toContain(clip);
    expect(layers.over).toContain(clip);
  });

  it('hands the grid, box and ruler lines of a 3-D axes to the GPU', () => {
    const layers = composeFigureGpuLayers(enginePrimitives(), [camera], new Set([handle]));
    const flatLines = [...layers.under, ...layers.over].filter(
      (primitive) => primitive.part === 2 || primitive.part === 3
    );
    expect(flatLines).toEqual([]);
    const engineLines = scene.parts.filter(
      (primitive) => primitive.part === 2 || primitive.part === 3
    );
    expect(layers.decorationMeshes).toHaveLength(engineLines.length);
    // Every mesh projects onto the pixels the engine drew for one of its line batches.
    for (const mesh of layers.decorationMeshes) {
      expect(mesh.drawFaces).toBe(false);
      expect(mesh.lineDepthBias).toBeLessThan(0);
      const positions = mesh.positions as Float32Array;
      const frameViewport = [
        camera.viewport[0] - camera.offset[0],
        camera.viewport[1] - camera.offset[1],
        camera.viewport[2],
        camera.viewport[3],
      ];
      const pixels: number[] = [];
      for (let k = 0; k < positions.length; k += 3) {
        const pixel = projectToPixels(
          mesh.model,
          camera.projection,
          frameViewport,
          positions[k],
          positions[k + 1],
          positions[k + 2]
        );
        // Bottom-origin frame pixels flip about the frame height, as the engine maps them.
        pixels.push(
          pixel[0] + camera.offset[0],
          camera.frame[1] - pixel[1] + (camera.offset[2] ?? 0)
        );
      }
      const nearest = Math.min(
        ...engineLines
          .filter((primitive) => primitive.points?.length === pixels.length)
          .map((primitive) =>
            Math.max(...pixels.map((value, k) => Math.abs(value - (primitive.points ?? [])[k])))
          )
      );
      expect(nearest).toBeLessThan(0.5);
    }
  });

  it('leaves a flat axes to the 2-D canvas, its box under the data for Layer bottom', () => {
    const flat = { ...camera, flat: true };
    const child = { kind: 'rect', x: 1, y: 2, w: 3, h: 4, fill: 'red', axes: handle, part: 11 };
    const primitives = [...enginePrimitives(), child as DrawPrimitive];
    const layers = composeFigureGpuLayers(primitives, [flat], new Set([handle]));
    expect(layers.decorationMeshes).toEqual([]);
    expect(layers.under.some((primitive) => primitive.part === 2)).toBe(true);
    expect(layers.over.some((primitive) => primitive.part === 3)).toBe(false);
    expect(layers.under.some((primitive) => primitive.part === 3)).toBe(true);
    expect(layers.under).toContain(child);
  });
  it('draws the box of a flat axes over the scene when it follows the GPU data', () => {
    const flat = { ...camera, flat: true };
    const lines = enginePrimitives()
      .filter((primitive) => primitive.part === 3)
      .map((primitive) => ({ ...primitive, after: 1 } as DrawPrimitive));
    const layers = composeFigureGpuLayers(lines, [flat], new Set([handle]), 1);
    expect(lines.length).toBeGreaterThan(0);
    expect(layers.over).toEqual(lines);
  });

  it('keeps everything under when no axes is drawn by the GPU', () => {
    const primitives = [background, ...enginePrimitives(), legend];
    const layers = composeFigureGpuLayers(primitives, [camera], new Set());
    expect(layers.over).toEqual([]);
    expect(layers.under).toEqual(primitives);
  });
});
//=============================================================================
describe('splitDepthLines', () => {
  const blob = (values: number[]) => new Uint8Array(new Float32Array(values).buffer);
  it('turns the strokes that carry their depth into screen-space line meshes', () => {
    const stem = (x: number): DrawPrimitive =>
      ({
        kind: 'line',
        x1: x,
        y1: 100,
        x2: x,
        y2: 50,
        depths: [0.2, 0.1],
        stroke: 'rgba(0,114,189,1)',
        width: 1,
      } as DrawPrimitive);
    const outline = {
      kind: 'polyline',
      count: 3,
      pointsB64: blob([10, 10, 20, 10, 20, 20]),
      depthsB64: blob([0.3, 0.3, 0.4]),
      stroke: 'rgba(0,0,0,1)',
      width: 2,
      dash: [4, 4],
    } as DrawPrimitive;
    const plain = { kind: 'line', x1: 0, y1: 0, x2: 5, y2: 5, stroke: 'red', width: 1 };
    const primitives = [
      { kind: 'clip', x: 50, y: 20, w: 400, h: 300 },
      stem(100),
      stem(120),
      outline,
      plain,
    ] as DrawPrimitive[];
    const { flat, meshes } = splitDepthLines(primitives, 560, 420);
    expect(flat).toEqual([primitives[0], plain]);
    expect(meshes).toHaveLength(2);
    // Two stems with the same look share a mesh: x, y in page pixels, then the depth.
    const stems = meshes[0];
    expect(Array.from(stems.positions as Float32Array).slice(0, 6)).toEqual([
      100,
      100,
      expect.closeTo(0.2, 6),
      100,
      50,
      expect.closeTo(0.1, 6),
    ]);
    expect((stems.lineIndices as Uint16Array).length).toBe(4);
    expect(stems.viewport).toEqual([50, 420 - 20 - 300, 400, 300]);
    expect(stems.lineColor[2]).toBeCloseTo(189 / 255, 6);
    // The projection sends the clip rectangle to the whole viewport.
    const project = (x: number, y: number) => [
      stems.projection[0] * x + stems.projection[12],
      stems.projection[5] * y + stems.projection[13],
    ];
    expect(project(50, 20)).toEqual([expect.closeTo(-1, 9), expect.closeTo(1, 9)]);
    expect(project(450, 320)).toEqual([expect.closeTo(1, 9), expect.closeTo(-1, 9)]);
    // A polyline becomes its segments and keeps its dashes.
    expect((meshes[1].lineIndices as Uint16Array).length).toBe(4);
    expect(meshes[1].lineDash).toEqual([4, 4]);
    expect(meshes[1].lineWidth).toBe(2);
  });

  it('leaves a stroke with a point behind the camera to the 2-D canvas', () => {
    const behind = {
      kind: 'line',
      x1: 0,
      y1: 0,
      x2: 5,
      y2: 5,
      depths: [0.2, 2],
      stroke: 'red',
      width: 1,
    } as DrawPrimitive;
    const { flat, meshes } = splitDepthLines([behind], 100, 100);
    expect(flat).toEqual([behind]);
    expect(meshes).toEqual([]);
  });
});
//=============================================================================
describe('planFigureScene', () => {
  it('leaves a frame without GPU geometry to the flat canvas', () => {
    const primitives = [background, legend, legendText];
    const plan = planFigureScene(primitives, [], [], undefined, 560, 420, false);
    expect(plan.flat).toBe(primitives);
    expect(plan.over).toEqual([]);
    expect(plan.markers).toEqual([]);
    expect(plan.sceneMeshes).toEqual([]);
  });
  it('shares a frame with GPU geometry as the panel does', () => {
    const cameras = [camera];
    const primitives = [background, ...enginePrimitives(), legend, legendText];
    const mesh = { id: 0 } as never;
    const plan = planFigureScene(primitives, [mesh], [], cameras, 560, 420, true);
    const layers = composeFigureGpuLayers(primitives, cameras, new Set([handle]));
    expect(plan.over).toEqual(layers.over);
    // The axes lines come first, the data after them.
    expect(plan.sceneMeshes.length).toBe(layers.decorationMeshes.length + 1);
    expect(plan.sceneMeshes[layers.decorationMeshes.length]).toBe(mesh);
    expect(plan.flat).toContain(background);
  });
});
//=============================================================================
describe('figureFlatLayers', () => {
  it('repaints the texts over the scene and keeps the rest below', () => {
    const { base, overlay, raster } = figureFlatLayers([background, clip, legendText, legend]);
    expect(raster).toBe(false);
    expect(base).toEqual([background, clip, legend]);
    expect(overlay.filter((primitive) => primitive.kind === 'text')).toEqual([legendText]);
    // The text keeps the clip it was drawn under.
    expect(overlay.map((primitive) => primitive.kind)).toEqual([
      'clipSave',
      'clip',
      'text',
      'clipRestore',
    ]);
  });
  it('gives the whole list to one layer when there is no text', () => {
    const primitives = [background, legend];
    const { base, overlay } = figureFlatLayers(primitives);
    expect(base).toBe(primitives);
    expect(overlay).toEqual([]);
  });
});
//=============================================================================
describe('flat axes', () => {
  const flatCamera: FigureAxesCamera = { ...camera, flat: true, meshMark: 0, gridMark: 0 };
  const curve = (after?: number): DrawPrimitive =>
    ({
      kind: 'polyline',
      count: 2,
      pointsB64: '',
      stroke: 'black',
      width: 1,
      axes: handle,
      part: 11,
      ...(after === undefined ? {} : { after }),
    } as unknown as DrawPrimitive);
  it('paints the data drawn after a mesh over the scene', () => {
    const first = curve();
    const last = curve(2);
    const layers = composeFigureGpuLayers(
      [background, first, last],
      [flatCamera],
      new Set([handle]),
      2
    );
    expect(layers.under).toContain(first);
    expect(layers.over).toContain(last);
    expect(layers.under).not.toContain(last);
  });
  it('keeps a later panel behind its own meshes when it is outside the earlier axes', () => {
    const panel: DrawPrimitive = { kind: 'rect', x: 0, y: 380, w: 560, h: 40, fill: 'navy' };
    const overlapping = { ...panel, y: 350 };
    const next = { ...flatCamera, handle: handle + 1, meshMark: 1, viewport: [0, 0, 560, 40] };
    const layers = composeFigureGpuLayers(
      [curve(1), panel, { ...curve(2), axes: next.handle }, overlapping],
      [flatCamera, next],
      new Set([handle, next.handle]),
      2
    );
    expect(layers.under).toContain(panel);
    expect(layers.over).toContain(overlapping);
  });
  it('layers its meshes in drawing order, the last one nearest', () => {
    const meshes = [{ id: 0 }, { id: 1 }, { id: 2 }] as never[];
    const plan = planFigureScene([background], meshes, [], [flatCamera], 560, 420, true);
    expect(plan.sceneMeshes.map((mesh) => mesh.depthLayer ?? 0)).toEqual([2, 1, 0]);
  });
  it('leaves the meshes of an axes with depth alone', () => {
    const meshes = [{ id: 0 }, { id: 1 }] as never[];
    const plan = planFigureScene([background], meshes, [], [camera], 560, 420, true);
    expect(plan.sceneMeshes.slice(-2).every((mesh) => mesh.depthLayer === undefined)).toBe(true);
  });
});
//=============================================================================
