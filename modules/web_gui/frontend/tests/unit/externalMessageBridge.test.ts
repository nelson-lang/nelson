//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { afterEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
const mocks = vi.hoisted(() => ({ applyStartupActions: vi.fn() }));
//=============================================================================
vi.mock('../../src/desktop/startupUrlActions', () => ({
  applyStartupActions: mocks.applyStartupActions,
  onStartupActionsReady: (callback: () => void) => {
    callback();
    return () => undefined;
  },
  startupWorkspaceFilePath: (file: string) => `/workspace/${file}`,
}));
//=============================================================================
import { installNelsonDesktopMessageBridge } from '../../src/desktop/externalMessages';
//=============================================================================
async function flush(): Promise<void> {
  await Promise.resolve();
  await Promise.resolve();
}
//=============================================================================
afterEach(() => {
  mocks.applyStartupActions.mockReset();
  vi.restoreAllMocks();
});
//=============================================================================
describe('desktop external message bridge', () => {
  it('converts run, open and script messages after the startup gate opens', async () => {
    mocks.applyStartupActions.mockResolvedValue(undefined);
    const remove = installNelsonDesktopMessageBridge();
    window.dispatchEvent(
      new MessageEvent('message', {
        data: { nelson: 'web-desktop', type: 'run', command: 'disp(42)' },
        origin: 'https://embed.example.test',
      })
    );
    window.dispatchEvent(
      new MessageEvent('message', {
        data: { nelson: 'web-desktop', type: 'open', path: '/workspace/demo.m' },
        origin: 'https://embed.example.test',
      })
    );
    window.dispatchEvent(
      new MessageEvent('message', {
        data: {
          nelson: 'web-desktop',
          type: 'script',
          name: 'from-message',
          content: 'x = 1;',
          run: true,
        },
        origin: 'https://embed.example.test',
      })
    );
    await flush();

    expect(mocks.applyStartupActions).toHaveBeenNthCalledWith(1, {
      openPath: null,
      script: null,
      command: 'disp(42)',
    });
    expect(mocks.applyStartupActions).toHaveBeenNthCalledWith(2, {
      openPath: '/workspace/demo.m',
      script: null,
      command: '',
    });
    expect(mocks.applyStartupActions).toHaveBeenNthCalledWith(3, {
      openPath: null,
      script: { file: 'from-message', content: 'x = 1;' },
      command: "run('/workspace/from-message')",
    });
    remove();
  });

  it('ignores malformed messages and absorbs a failed action with no reply target', async () => {
    mocks.applyStartupActions.mockRejectedValueOnce(new Error('offline'));
    const remove = installNelsonDesktopMessageBridge();
    window.dispatchEvent(new MessageEvent('message', { data: { nelson: 'web-desktop' } }));
    window.dispatchEvent(
      new MessageEvent('message', {
        data: { nelson: 'web-desktop', type: 'run', command: 'bad' },
      })
    );
    await flush();
    expect(mocks.applyStartupActions).toHaveBeenCalledOnce();
    remove();
  });
});
//=============================================================================
