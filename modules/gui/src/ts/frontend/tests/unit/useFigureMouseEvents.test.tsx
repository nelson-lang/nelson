//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { act, useRef } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
const mocks = vi.hoisted(() => ({ rpc: vi.fn() }));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({ rpc: mocks.rpc }));
import { useFigureMouse } from '../../src/panels/useFigureMouse';
//=============================================================================
function FigureStage({
  size = { height: 100, width: 200 },
}: {
  size?: { height: number; width: number } | null;
}) {
  const ref = useRef<HTMLDivElement>(null);
  const handlers = useFigureMouse(42, ref, size);
  return (
    <div ref={ref} {...handlers}>
      <canvas />
      <span>control</span>
    </div>
  );
}
//=============================================================================
let host: HTMLDivElement;
let root: Root;
async function flush(): Promise<void> {
  for (let i = 0; i < 4; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  mocks.rpc.mockResolvedValue({ motion: true, ok: true });
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});
//=============================================================================
describe('useFigureMouse', () => {
  it('sends canvas press, motion and release events in figure coordinates', async () => {
    await act(async () => root.render(<FigureStage />));
    const stage = host.firstElementChild as HTMLDivElement;
    vi.spyOn(stage, 'getBoundingClientRect').mockReturnValue({
      bottom: 60,
      height: 50,
      left: 5,
      right: 105,
      top: 10,
      width: 100,
      x: 5,
      y: 10,
      toJSON: () => ({}),
    });
    const canvas = stage.querySelector('canvas')!;
    act(() =>
      canvas.dispatchEvent(new MouseEvent('mousedown', { bubbles: true, clientX: 55, clientY: 35 }))
    );
    act(() => window.dispatchEvent(new MouseEvent('mousemove', { clientX: 65, clientY: 25 })));
    act(() => window.dispatchEvent(new MouseEvent('mouseup', { clientX: 75, clientY: 15 })));
    await flush();

    expect(mocks.rpc).toHaveBeenCalledWith(
      'figure.mouseEvent',
      expect.objectContaining({ action: 'press', handle: 42, x: 100, y: 50 })
    );
    expect(mocks.rpc).toHaveBeenCalledWith(
      'figure.mouseEvent',
      expect.objectContaining({ action: 'motion', handle: 42 })
    );
    expect(mocks.rpc).toHaveBeenCalledWith(
      'figure.mouseEvent',
      expect.objectContaining({ action: 'release', handle: 42 })
    );
  });

  it('ignores controls and avoids sends when the figure has no measured size', async () => {
    await act(async () => root.render(<FigureStage size={null} />));
    const stage = host.firstElementChild as HTMLDivElement;
    act(() =>
      stage.querySelector('span')!.dispatchEvent(new MouseEvent('mousedown', { bubbles: true }))
    );
    act(() => stage.dispatchEvent(new MouseEvent('mousemove', { bubbles: true, buttons: 0 })));
    await flush();
    expect(mocks.rpc).not.toHaveBeenCalled();
  });
});
//=============================================================================
