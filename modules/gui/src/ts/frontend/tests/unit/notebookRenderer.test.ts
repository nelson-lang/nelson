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
  bridgeDispose: vi.fn(),
  bye: vi.fn(),
  liveDestroy: vi.fn(),
  mountLive: vi.fn(),
  requestLive: vi.fn(),
  staticDestroy: vi.fn(),
  staticRender: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/replayer/sceneReplayer', () => ({
  isNelsonFigureScene: (value: { valid?: boolean } | null) => value?.valid === true,
  renderNelsonFigureScene: mocks.staticRender,
  sceneFigureHandle: () => 7,
}));
vi.mock('../../src/replayer/notebookFigureLive', () => ({ mountLiveFigure: mocks.mountLive }));
vi.mock('../../src/replayer/notebookBridge', () => ({
  NotebookFigureBridge: class {
    canGoLive(): boolean {
      return true;
    }
    requestLive = mocks.requestLive;
    bye = mocks.bye;
    dispose = mocks.bridgeDispose;
  },
}));
import { activate } from '../../src/replayer/notebookRenderer';
//=============================================================================
beforeEach(() => {
  mocks.staticRender.mockResolvedValue({ destroy: mocks.staticDestroy });
  mocks.mountLive.mockReturnValue({ destroy: mocks.liveDestroy });
  mocks.requestLive.mockResolvedValue({ live: true });
});
afterEach(() => {
  document.body.replaceChildren();
  vi.clearAllMocks();
});
//=============================================================================
describe('notebook renderer', () => {
  it('shows an unsupported-scene message when neither item payload is a scene', async () => {
    const renderer = activate();
    const target = document.createElement('div');
    await renderer.renderOutputItem(
      {
        id: 'bad',
        mime: 'application/json',
        json: () => {
          throw new Error('bad');
        },
        text: () => '{}',
      },
      target
    );
    expect(target.textContent).toContain('unsupported or malformed scene');
  });

  it('replaces a static figure with a live panel and tears down all resources', async () => {
    const renderer = activate({ postMessage: vi.fn() });
    const target = document.createElement('div');
    await renderer.renderOutputItem(
      { id: 'figure', mime: 'application/json', json: () => ({ valid: true }), text: () => '' },
      target
    );
    expect(mocks.staticRender).toHaveBeenCalledOnce();
    expect(mocks.staticDestroy).toHaveBeenCalledOnce();
    expect(mocks.mountLive).toHaveBeenCalledWith(target, 7, 'Figure 8');
    renderer.disposeOutputItem('figure');
    expect(mocks.liveDestroy).toHaveBeenCalledOnce();
    expect(mocks.bye).toHaveBeenCalledWith('figure');
    renderer.disposeOutputItem();
    expect(mocks.bridgeDispose).toHaveBeenCalledOnce();
  });
});
//=============================================================================
