//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
const mocks = vi.hoisted(() => ({
  state: {
    selectedId: 'block-1',
    blocks: new Map<string, any>(),
    isPanning: false,
    routingDirty: true,
    suppressNextCanvasClick: false,
    dirtyBlocks: new Set<string>(),
    loadedSubsystems: new Map<string, unknown>(),
  },
  viewBox: { x: 0, y: 0, w: 400, h: 200 },
  getViewBox: vi.fn(),
  setViewBox: vi.fn(),
  getZoomScale: vi.fn(),
  setZoomScale: vi.fn(),
  clampZoomScale: vi.fn(),
  initTooltip: vi.fn(),
  updateViewBoxWithAnchor: vi.fn(),
  updateGrid: vi.fn(),
  setStatus: vi.fn(),
  getViewportSize: vi.fn(),
  deepClone: vi.fn(),
}));
//=============================================================================
vi.mock('./state.js', () => ({ state: mocks.state }));
vi.mock('./workspace-handlers.js', () => ({
  getViewBox: mocks.getViewBox,
  setViewBox: mocks.setViewBox,
  getZoomScale: mocks.getZoomScale,
  setZoomScale: mocks.setZoomScale,
  clampZoomScale: mocks.clampZoomScale,
}));
vi.mock('../utils/i18n.js', () => ({
  t: (text: string, values?: Record<string, unknown>) =>
    values ? text.replace(/\{(\w+)\}/g, (_match, name) => String(values[name] ?? '')) : text,
}));
vi.mock('./tooltip.js', () => ({ initTooltip: mocks.initTooltip }));
vi.mock('./canvas-interaction.js', () => ({
  updateViewBoxWithAnchor: mocks.updateViewBoxWithAnchor,
  updateGrid: mocks.updateGrid,
}));
vi.mock('../FieldNames.js', () => ({ kSubSystemType: 'Subsystem' }));
vi.mock('./event-context.js', () => ({
  _setStatus: mocks.setStatus,
  deepClone: mocks.deepClone,
  getViewportSize: mocks.getViewportSize,
}));
import { initCanvasEvents } from './canvas-events';
//=============================================================================
function eventWith<T extends Event>(type: string, properties: Record<string, unknown>): T {
  const event = new Event(type, { bubbles: true, cancelable: true });
  Object.assign(event, properties);
  return event as T;
}
//=============================================================================
beforeEach(() => {
  document.body.innerHTML =
    '<button id="printBtn"></button><div id="canvas"></div><svg id="svg"></svg>';
  mocks.state.blocks.clear();
  mocks.state.blocks.set('block-1', { id: 'block-1', rotation: 0 });
  mocks.state.isPanning = false;
  mocks.state.routingDirty = true;
  mocks.state.suppressNextCanvasClick = false;
  mocks.state.dirtyBlocks.clear();
  mocks.state.loadedSubsystems.clear();
  mocks.viewBox = { x: 0, y: 0, w: 400, h: 200 };
  mocks.getViewBox.mockImplementation(() => mocks.viewBox);
  mocks.getZoomScale.mockReturnValue(2);
  mocks.clampZoomScale.mockImplementation((value: number) => value);
  mocks.getViewportSize.mockReturnValue({ w: 1000, h: 600 });
  mocks.deepClone.mockImplementation((value: unknown) => value);
  vi.stubGlobal('matchMedia', () => ({ matches: false }));
  vi.stubGlobal('print', vi.fn());
});
//=============================================================================
afterEach(() => {
  document.body.innerHTML = '';
  delete (window as any).blockTemplates;
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});
//=============================================================================
describe('canvas event wiring', () => {
  it('handles rotation, zoom, panning, selection, drops, and viewport updates', () => {
    const svg = document.getElementById('svg') as unknown as SVGSVGElement;
    const rotate = document.createElement('button');
    svg.setPointerCapture = vi.fn();
    svg.releasePointerCapture = vi.fn();
    Object.defineProperty(svg, 'clientWidth', { configurable: true, value: 400 });
    Object.defineProperty(svg, 'clientHeight', { configurable: true, value: 200 });
    const renderer = {
      updateBlockTransform: vi.fn(),
      updateConnections: vi.fn(),
      clientToSvg: vi.fn(() => ({ x: 200, y: 100 })),
      clearPending: vi.fn(),
      selectBlock: vi.fn(),
      selectConnection: vi.fn(),
      createBlock: vi.fn(() => ({ id: 'new-block' })),
      insertBlockOnWire: vi.fn(),
    };
    const updateStatusBar = vi.fn();
    initCanvasEvents({
      rendererRef: { current: renderer },
      statusEl: document.createElement('div'),
      _rotateSelectionBtn: rotate,
      svg,
      updateStatusBar,
    } as any);

    document.getElementById('printBtn')!.click();
    rotate.click();
    expect(window.print).toHaveBeenCalledOnce();
    expect(mocks.state.blocks.get('block-1').rotation).toBe(90);
    expect(renderer.updateBlockTransform).toHaveBeenCalledOnce();

    svg.dispatchEvent(eventWith<WheelEvent>('wheel', { deltaY: -1, clientX: 20, clientY: 30 }));
    expect(mocks.setZoomScale).toHaveBeenCalledWith(2.2);
    expect(mocks.updateViewBoxWithAnchor).toHaveBeenCalledWith(
      2.2,
      { x: 200, y: 100 },
      mocks.viewBox
    );
    expect(updateStatusBar).toHaveBeenCalledWith(null, null, 2.2);

    svg.dispatchEvent(
      eventWith<PointerEvent>('pointerdown', { button: 0, clientX: 100, clientY: 80, pointerId: 5 })
    );
    svg.dispatchEvent(
      eventWith<PointerEvent>('pointermove', { clientX: 80, clientY: 70, pointerId: 5 })
    );
    svg.dispatchEvent(eventWith<PointerEvent>('pointerup', { pointerId: 5 }));
    expect(mocks.setViewBox).toHaveBeenCalledWith({ x: 20, y: 10, w: 400, h: 200 });
    expect(mocks.updateGrid).toHaveBeenCalled();
    expect(renderer.updateConnections).toHaveBeenCalledWith(true);

    svg.dispatchEvent(new MouseEvent('click', { bubbles: true }));
    expect(renderer.clearPending).toHaveBeenCalledOnce();
    expect(renderer.selectBlock).toHaveBeenCalledWith(null);

    (window as any).blockTemplates = { Gain: { width: 80, height: 40 } };
    svg.dispatchEvent(
      eventWith<DragEvent>('drop', {
        clientX: 20,
        clientY: 30,
        dataTransfer: { getData: () => JSON.stringify({ type: 'Gain' }) },
      })
    );
    expect(renderer.createBlock).toHaveBeenCalledWith('Gain', 160, 80, {});
    expect(renderer.insertBlockOnWire).toHaveBeenCalledWith('new-block', { x: 200, y: 100 });
    expect(mocks.state.dirtyBlocks).toContain('new-block');
    expect(mocks.setStatus).toHaveBeenCalledWith(expect.anything(), 'Added Gain', 'success', 2000);

    window.dispatchEvent(new Event('resize'));
    expect(mocks.setViewBox).toHaveBeenCalledWith({ x: -50, y: -50, w: 500, h: 300 });
  });
});
//=============================================================================
