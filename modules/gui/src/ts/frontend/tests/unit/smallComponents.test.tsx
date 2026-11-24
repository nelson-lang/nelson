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
import { createRoot, type Root } from 'react-dom/client';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
const mocks = vi.hoisted(() => ({
  rpc: vi.fn(),
  status: vi.fn(),
  upload: vi.fn(),
  unlock: vi.fn(),
  selectVariable: vi.fn(),
  closeVariable: vi.fn(),
  variableHost: { active: null as string | null, names: [] as string[] },
}));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({ onPush: vi.fn(() => () => undefined), rpc: mocks.rpc }));
vi.mock('../../src/desktop/currentDirectory', () => ({
  getCurrentDirectory: () => ({ cwd: '/work' }),
}));
vi.mock('../../src/desktop/localFiles', () => ({ uploadLocalFiles: mocks.upload }));
vi.mock('../../src/desktop/statusMessage', () => ({ showStatusMessage: mocks.status }));
vi.mock('../../src/wasm/webAudio', () => ({
  isWasmAudioUnlockPending: () => true,
  unlockWasmAudio: mocks.unlock,
  WEB_AUDIO_UNLOCKED_EVENT: 'audio-unlocked',
  WEB_AUDIO_UNLOCK_REQUIRED_EVENT: 'audio-required',
}));
vi.mock('../../src/desktop/capabilities', () => ({
  getConfigUrls: () => ({
    newsfeed: 'https://news.test/feed',
    releases: 'https://news.test/releases',
  }),
}));
vi.mock('../../src/desktop/variableHost', () => ({
  closeVariable: mocks.closeVariable,
  selectVariable: mocks.selectVariable,
  useVariableHost: () => mocks.variableHost,
}));
vi.mock('../../src/panels/VariableEditorPanel', () => ({
  VariableEditorPanel: ({ name }: { name: string }) => (
    <div data-testid="variable-editor">{name}</div>
  ),
}));
vi.mock('../../src/components/DesktopIcon', () => ({ DesktopIcon: () => <span /> }));
vi.mock('../../src/i18n', () => ({
  t: (text: string) => text,
  tf: (text: string, value: unknown) => text.replace('%1', String(value)),
}));
import { LocalFileDropHost } from '../../src/components/LocalFileDropHost';
import { AudioUnlockHost } from '../../src/components/AudioUnlockHost';
import { NewsfeedPanel } from '../../src/panels/NewsfeedPanel';
import { VariablesEditorHost } from '../../src/panels/VariablesEditorHost';
//=============================================================================
let root: Root;
let host: HTMLDivElement;
async function flush(): Promise<void> {
  for (let i = 0; i < 6; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
function dragEvent(type: string, files: File[] = []): DragEvent {
  const event = new Event(type, { bubbles: true, cancelable: true });
  Object.assign(event, { dataTransfer: { types: ['Files'], files, dropEffect: '' } });
  return event as DragEvent;
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  mocks.upload.mockResolvedValue(undefined);
  mocks.status.mockReset();
  mocks.unlock.mockResolvedValue(true);
  mocks.variableHost.active = null;
  mocks.variableHost.names = [];
  mocks.rpc.mockImplementation((method: string) => {
    if (method === 'newsfeed.list')
      return Promise.resolve({
        feed: {
          title: 'News',
          items: [
            {
              title: 'Release',
              link: 'https://news.test/release',
              summary: '<b>Hello</b> world',
              date: 'today',
            },
          ],
        },
      });
    if (method === 'workspace.list')
      return Promise.resolve({ variables: [{ name: 'A' }, { name: 'B' }] });
    return Promise.resolve({});
  });
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
//=============================================================================
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});
//=============================================================================
describe('small desktop components', () => {
  it('shows an upload target for dropped files and starts the upload in the current directory', async () => {
    await act(async () => root.render(<LocalFileDropHost />));
    act(() => window.dispatchEvent(dragEvent('dragenter')));
    expect(host.textContent).toContain('Drop files');
    const file = new File(['data'], 'input.csv');
    act(() => window.dispatchEvent(dragEvent('drop', [file])));
    await flush();
    expect(mocks.upload).toHaveBeenCalledWith([file], '/work');
    expect(host.textContent).toBe('');
  });

  it('ignores non-file drags and reports failed file uploads', async () => {
    mocks.upload.mockRejectedValueOnce(new Error('disk full'));
    await act(async () => root.render(<LocalFileDropHost />));
    const textDrag = new Event('dragenter', { bubbles: true, cancelable: true });
    Object.assign(textDrag, { dataTransfer: { types: ['text/plain'], files: [] } });
    act(() => window.dispatchEvent(textDrag));
    expect(host.textContent).toBe('');

    act(() => window.dispatchEvent(dragEvent('dragover')));
    expect(host.textContent).toContain('Drop files');
    act(() => window.dispatchEvent(dragEvent('dragleave')));
    expect(host.textContent).toBe('');
    act(() => window.dispatchEvent(dragEvent('drop')));
    expect(mocks.upload).not.toHaveBeenCalled();

    const file = new File(['data'], 'failed.csv');
    act(() => window.dispatchEvent(dragEvent('drop', [file])));
    await flush();
    expect(mocks.status).toHaveBeenCalledWith('disk full');
  });

  it('unlocks browser audio and hides the prompt after the unlocked event', async () => {
    await act(async () => root.render(<AudioUnlockHost />));
    const button = host.querySelector('button')!;
    act(() => button.click());
    await flush();
    expect(mocks.unlock).toHaveBeenCalledOnce();
    act(() => window.dispatchEvent(new Event('audio-unlocked')));
    expect(host.textContent).toBe('');
  });

  it('renders sanitized news summaries and opens workspace variables', async () => {
    await act(async () => root.render(<NewsfeedPanel />));
    await flush();
    expect(host.textContent).toContain('Hello world');
    expect(host.querySelector('a')?.getAttribute('href')).toBe('https://news.test/release');

    await act(async () => root.render(<VariablesEditorHost />));
    await flush();
    const select = host.querySelector('select')!;
    Object.getOwnPropertyDescriptor(HTMLSelectElement.prototype, 'value')?.set?.call(select, 'A');
    act(() => select.dispatchEvent(new Event('change', { bubbles: true })));
    expect(mocks.selectVariable).toHaveBeenCalledWith('A');

    mocks.variableHost.active = 'A';
    mocks.variableHost.names = ['A'];
    await act(async () => root.render(<VariablesEditorHost />));
    expect(host.querySelector('[data-testid="variable-editor"]')?.textContent).toBe('A');
    act(() =>
      host
        .querySelector('[aria-label="Close variable A"]')!
        .dispatchEvent(new MouseEvent('click', { bubbles: true }))
    );
    expect(mocks.closeVariable).toHaveBeenCalledWith('A');
  });
});
//=============================================================================
