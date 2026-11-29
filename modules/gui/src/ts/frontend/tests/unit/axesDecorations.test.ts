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
import { solveAxesProjection } from '../../src/panels/axesCamera';
import { layoutAxesDecorations } from '../../src/panels/axesDecorations';
import type { DrawPrimitive, FigureAxesCamera } from '../../src/rpc/types';
//=============================================================================
// Decoration primitives drawn by the engine: scenes under several views each.
interface EnginePrimitive {
  part: number;
  kind: string;
  points?: number[];
  x?: number;
  y?: number;
  text?: string;
  align?: string;
  rotation?: number;
  stroke?: string;
  fill?: string;
  color?: string;
  width?: number;
  dash?: number[];
  size?: number;
}
interface DecorationCase {
  scene: string;
  view: [number, number];
  camera: FigureAxesCamera;
  parts: EnginePrimitive[];
}
const fixture = process.env.NELSON_DECOR_FIXTURE ?? 'tests/fixtures/axesDecorations.json';
const cases: DecorationCase[] = JSON.parse(readFileSync(resolve(process.cwd(), fixture), 'utf8'));
//=============================================================================
const pointsOf = (primitive: DrawPrimitive): number[] => {
  const blob = (primitive as { pointsB64?: Uint8Array }).pointsB64;
  if (!(blob instanceof Uint8Array)) return [];
  return Array.from(new Float32Array(blob.buffer, blob.byteOffset, blob.byteLength / 4));
};
// Largest coordinate gap between two primitives, Infinity when they are not alike.
function gap(engine: EnginePrimitive, page: DrawPrimitive): number {
  const mine = page as unknown as EnginePrimitive;
  if (engine.kind !== mine.kind) return Infinity;
  if (engine.kind === 'text') {
    if (engine.text !== mine.text || engine.align !== mine.align) return Infinity;
    if (engine.color !== mine.color || engine.size !== mine.size) return Infinity;
    if (Math.abs((engine.rotation ?? 0) - (mine.rotation ?? 0)) > 1e-9) return Infinity;
    return Math.max(
      Math.abs((engine.x ?? 0) - (mine.x ?? 0)),
      Math.abs((engine.y ?? 0) - (mine.y ?? 0))
    );
  }
  if ((engine.stroke ?? '') !== (mine.stroke ?? '') || (engine.fill ?? '') !== (mine.fill ?? '')) {
    return Infinity;
  }
  if ((engine.width ?? 0) !== (mine.width ?? 0)) return Infinity;
  if (JSON.stringify(engine.dash ?? []) !== JSON.stringify(mine.dash ?? [])) return Infinity;
  const a = engine.points ?? [];
  const b = pointsOf(page);
  if (a.length !== b.length) return Infinity;
  let worst = 0;
  for (let k = 0; k < a.length; k++) worst = Math.max(worst, Math.abs(a[k] - b[k]));
  return worst;
}
//=============================================================================
describe('layoutAxesDecorations', () => {
  it('draws every decoration part where the engine draws it', () => {
    const failures: string[] = [];
    let compared = 0;
    for (const entry of cases) {
      const solved = solveAxesProjection(entry.camera, entry.view[0], entry.view[1]);
      const layout = layoutAxesDecorations(entry.camera, solved, entry.view[0], entry.view[1]);
      expect(layout, `${entry.scene} ${entry.view}`).not.toBeNull();
      for (let part = 1; part <= 6; part++) {
        const engine = entry.parts.filter((primitive) => primitive.part === part);
        const page = (layout?.parts.get(part) ?? []).slice();
        const label = `${entry.scene} ${entry.view} part ${part}`;
        if (engine.length !== page.length) {
          failures.push(`${label}: ${engine.length} engine primitives, ${page.length} on the page`);
          continue;
        }
        // Depth sorting may reorder the engine primitives: pair each with its nearest.
        for (const primitive of engine) {
          let best = -1;
          let bestGap = Infinity;
          page.forEach((candidate, index) => {
            const distance = gap(primitive, candidate);
            if (distance < bestGap) {
              bestGap = distance;
              best = index;
            }
          });
          compared += 1;
          if (best < 0 || bestGap > 0.5) {
            failures.push(`${label}: ${primitive.kind} off by ${bestGap}`);
            break;
          }
          page.splice(best, 1);
        }
      }
    }
    expect(compared).toBeGreaterThan(cases.length * 5);
    expect(failures.slice(0, 40), `${failures.length} mismatches`).toEqual([]);
  });

  it('places the axis labels where the engine places them', () => {
    const failures: string[] = [];
    let compared = 0;
    for (const entry of cases) {
      const solved = solveAxesProjection(entry.camera, entry.view[0], entry.view[1]);
      const layout = layoutAxesDecorations(entry.camera, solved, entry.view[0], entry.view[1]);
      for (let part = 7; part <= 9; part++) {
        const engine = entry.parts.filter(
          (primitive) => primitive.part === part && primitive.kind === 'text'
        );
        const placed = layout?.labels.get(part);
        const label = `${entry.scene} ${entry.view} part ${part}`;
        if (engine.length !== (placed ? 1 : 0)) {
          failures.push(`${label}: ${engine.length} engine labels, ${placed ? 1 : 0} placed`);
          continue;
        }
        if (!placed) continue;
        compared += 1;
        const [text] = engine;
        const distance = Math.hypot((text.x ?? 0) - placed.x, (text.y ?? 0) - placed.y);
        // The engine anchors a label on a whole pixel: allow that one pixel.
        if (distance > 1.5 || text.align !== placed.align) {
          failures.push(`${label}: off by ${distance}, ${text.align} / ${placed.align}`);
        } else if (Math.abs((text.rotation ?? 0) - placed.rotation) > 1e-6) {
          failures.push(`${label}: rotation ${text.rotation} / ${placed.rotation}`);
        }
      }
    }
    expect(compared).toBeGreaterThan(30);
    expect(failures.slice(0, 40), `${failures.length} mismatches`).toEqual([]);
  });
});
//=============================================================================
