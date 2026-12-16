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
import type { FigureDisplayListResult } from '../../src/rpc/types';
//=============================================================================
const mocks = vi.hoisted(() => ({ createPinch: vi.fn(), rpc: vi.fn() }));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({ rpc: mocks.rpc, onPush: () => () => undefined }));
vi.mock('../../src/panels/figurePinch', () => ({ createFigurePinch: mocks.createPinch }));
vi.mock('../../src/i18n', () => ({ t: (text: string) => text }));
import { useFigureExport } from '../../src/panels/useFigureExport';
import { useFigurePinch } from '../../src/panels/useFigurePinch';
//=============================================================================
function ExportHarness(): JSX.Element {
  const { exportFigure, exporting, exportError } = useFigureExport(4);
  return (
    <>
      <button onClick={() => void exportFigure('png')}>Export</button>
      <span data-testid="exporting">{String(exporting)}</span>
      <span data-testid="error">{exportError}</span>
    </>
  );
}
function PinchHarness(): JSX.Element {
  const stage = useRef<HTMLDivElement>(null);
  useFigurePinch(
    7,
    stage,
    {
      handle: 7,
      width: 100,
      height: 100,
      primitives: [],
      rotatableAxes: [],
    } as FigureDisplayListResult,
    vi.fn(),
    vi.fn(() => Promise.resolve())
  );
  return <div ref={stage} data-testid="stage" />;
}
//=============================================================================
let host: HTMLDivElement;
let root: Root;
async function flush(): Promise<void> {
  for (let i = 0; i < 5; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  mocks.rpc.mockResolvedValue({ bytes: [1, 2, 3] });
  mocks.createPinch.mockReturnValue({
    down: vi.fn(),
    move: vi.fn(),
    up: vi.fn(),
    dispose: vi.fn(),
  });
  vi.stubGlobal('URL', {
    ...URL,
    createObjectURL: vi.fn(() => 'blob:test'),
    revokeObjectURL: vi.fn(),
  });
  vi.spyOn(HTMLAnchorElement.prototype, 'click').mockImplementation(() => undefined);
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});
//=============================================================================
describe('figure hooks', () => {
  it('exports figure bytes as a download and surfaces export errors', async () => {
    await act(async () => root.render(<ExportHarness />));
    act(() => host.querySelector('button')!.click());
    await flush();
    expect(mocks.rpc).toHaveBeenCalledWith('figure.action', {
      handle: 4,
      request: { action: 'export', format: 'png', scale: 1 },
    });
    expect(HTMLAnchorElement.prototype.click).toHaveBeenCalled();

    mocks.rpc.mockResolvedValueOnce({ queued: true });
    act(() => host.querySelector('button')!.click());
    await flush();
    expect(host.querySelector('[data-testid="error"]')?.textContent).toContain('available');
  });

  it('attaches and disposes pinch handlers for a live figure stage', async () => {
    await act(async () => root.render(<PinchHarness />));
    expect(mocks.createPinch).toHaveBeenCalledOnce();
    act(() => root.unmount());
    expect(mocks.createPinch.mock.results[0]?.value.dispose).toHaveBeenCalledOnce();
  });
});
//=============================================================================
