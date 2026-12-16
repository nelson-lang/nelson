//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it } from 'vitest';
import { parseFigureProperty } from '../../src/panels/FigureInspector';
import { mockFigureAction } from '../../src/rpc/mockFigureActions';
import { figureStateArrays } from '../../src/rpc/figureTypes';
import type { FigureInspectorState } from '../../src/rpc/figureTypes';
//=============================================================================
describe('figure property editing', () => {
  it('preserves text and parses finite scalar and vector values', () => {
    expect(parseFigureProperty("A 'quoted' title", 'text')).toBe("A 'quoted' title");
    expect(parseFigureProperty('2.5', 'number', 1)).toBe(2.5);
    expect(parseFigureProperty('[-1, 2e3]', 'vector', 2)).toEqual([-1, 2000]);
    expect(parseFigureProperty('0 0.5 1', 'color', 3)).toEqual([0, 0.5, 1]);
    expect(parseFigureProperty('#2266ad', 'color')).toBe('#2266ad');
    expect(parseFigureProperty('none', 'color')).toBe('none');
  });
  it('rejects incomplete, non-finite and incorrectly sized edits', () => {
    expect(() => parseFigureProperty('', 'number', 1)).toThrow();
    expect(() => parseFigureProperty('NaN', 'number', 1)).toThrow();
    expect(() => parseFigureProperty('1, Infinity', 'vector', 2)).toThrow();
    expect(() => parseFigureProperty('1, 2, 3', 'vector', 2)).toThrow();
  });
  it('normalizes scalar and empty collections returned by the engine JSON encoder', () => {
    const state = {
      axes: { handle: 42, objects: { handle: 77 } },
    } as unknown as FigureInspectorState;
    expect(figureStateArrays(state).axes[0].objects[0].handle).toBe(77);
    expect(figureStateArrays({ axes: [] } as unknown as FigureInspectorState).axes).toEqual([]);
  });
  it('keeps a named figure unchanged during a mock state read', () => {
    const figure = { handle: 0, title: 'Control demo', kind: 'line' };
    const result = mockFigureAction(
      figure,
      { action: 'state' },
      { handle: 0, width: 640, height: 480, primitives: [] }
    );
    expect(figure.title).toBe('Control demo');
    expect(result).toMatchObject({ state: { name: 'Control demo', numberTitle: 'off' } });
  });

  it('round-trips figure, axes and object actions and exports every mock format', () => {
    const figure = { handle: 2, title: 'Figure 3: Initial', kind: 'surf' };
    const displayList = {
      handle: 2,
      width: 120,
      height: 80,
      primitives: [{ kind: 'rect' as const, x: 0, y: 0, w: 120, h: 80, fill: '#fff' }],
      view: [10, 20] as [number, number],
      rotatableAxes: [{ handle: 2001, rect: [0, 0, 1, 1], view: [10, 20] as [number, number] }],
    };
    const action = (request: Record<string, unknown>) =>
      mockFigureAction(figure, request, displayList) as {
        state: FigureInspectorState;
        displayList?: { view?: number[] };
        bytes?: number[];
        point?: { found: boolean; pixel: number[] };
      };

    expect(
      action({
        action: 'properties',
        target: 'figure',
        properties: { Name: 'Export', NumberTitle: 'on', Color: [0, 0, 0] },
      }).state
    ).toMatchObject({ name: 'Export', numberTitle: 'on', color: [0, 0, 0] });
    expect(figure.title).toBe('Figure 3: Export');
    expect(
      action({ action: 'properties', target: 'title', properties: { String: 'Axes title' } }).state
    ).toMatchObject({ axes: [expect.objectContaining({ title: 'Axes title' })] });
    expect(
      action({
        action: 'properties',
        objectHandle: 20002,
        properties: { Visible: 'off', LineWidth: 3 },
      }).state.axes[0].objects[0]
    ).toMatchObject({ visible: 'off', LineWidth: 3 });

    expect(action({ action: 'view', azimuth: 40, elevation: 30 }).displayList?.view).toEqual([
      40, 30,
    ]);
    expect(action({ action: 'zoom', factor: 2 }).state.axes[0].CameraViewAngle).toBe(5);
    action({ action: 'pan', dxFrac: 0.1, dyFrac: -0.1 });
    expect((window as unknown as { __mockLastPan?: unknown }).__mockLastPan).toMatchObject({
      dxFrac: 0.1,
    });
    expect(action({ action: 'floor', enabled: true }).state.axes[0].projectionFloor).toBe(true);
    expect(action({ action: 'fit' }).state.axes[0]).toMatchObject({
      XLim: [0, 10],
      YLim: [0, 10],
      CameraViewAngle: 10,
    });
    expect(action({ action: 'pick', x: 12, y: 34 }).point).toEqual({
      found: true,
      axesHandle: 2001,
      objectHandle: 20002,
      index: 1,
      position: [0, 0, 0],
      pixel: [12, 34],
    });

    const svg = new TextDecoder().decode(
      Uint8Array.from(action({ action: 'export', format: 'svg' }).bytes ?? [])
    );
    const pdf = new TextDecoder().decode(
      Uint8Array.from(action({ action: 'export', format: 'pdf' }).bytes ?? [])
    );
    const png = action({ action: 'export', format: 'png' }).bytes;
    expect(svg).toContain('<svg');
    expect(pdf).toContain('%PDF-1.4');
    expect(png!.length).toBeGreaterThan(8);
  });
});
//=============================================================================
