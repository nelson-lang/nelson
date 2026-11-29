//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { act } from 'react';
import { createRoot } from 'react-dom/client';
import { afterEach, expect, it, vi } from 'vitest';
import { FigureWebGlCanvas } from '../../src/panels/FigureWebGlCanvas';
//=============================================================================
vi.mock('../../src/rpc/client', () => ({ rpc: vi.fn(), onPush: vi.fn(() => () => undefined) }));
let dispose: () => void;
afterEach(() => {
  dispose?.();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});
//=============================================================================
it('says that WebGL 2 is missing when the browser cannot create it', async () => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  vi.spyOn(HTMLCanvasElement.prototype, 'getContext').mockReturnValue(null);
  const host = document.createElement('div');
  document.body.append(host);
  const root = createRoot(host);
  dispose = () => {
    act(() => root.unmount());
    host.remove();
  };
  const onBackendChange = vi.fn();
  await act(async () => {
    root.render(
      <FigureWebGlCanvas
        handle={1}
        meshes={[]}
        width={200}
        height={100}
        onBackendChange={onBackendChange}
      />
    );
  });
  expect(onBackendChange).toHaveBeenCalledWith('unavailable');
  const message = host.querySelector('[data-figure-message="webgl-unavailable"]');
  expect(message?.textContent).toBe('This figure needs WebGL 2, which is not available here.');
  // The canvas that could not be drawn is hidden: nothing blank covers the message.
  expect(host.querySelector('canvas')?.style.display).toBe('none');
});
//=============================================================================
