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
  changeCurrentDirectory: vi.fn(),
  openDesktopPicker: vi.fn(),
  refreshCurrentDirectory: vi.fn(),
  showStatusMessage: vi.fn(),
  state: {
    cwd: '/workspace',
    separator: '/',
    recentDirectories: ['/workspace', '/tmp'],
  },
}));
//=============================================================================
vi.mock('../../src/desktop/currentDirectory', () => ({
  changeCurrentDirectory: mocks.changeCurrentDirectory,
  refreshCurrentDirectory: mocks.refreshCurrentDirectory,
  useCurrentDirectory: () => mocks.state,
}));
vi.mock('../../src/components/DesktopFilePickerHost', () => ({
  openDesktopPicker: mocks.openDesktopPicker,
}));
vi.mock('../../src/desktop/statusMessage', () => ({
  showStatusMessage: mocks.showStatusMessage,
}));
import { CurrentDirectoryControl } from '../../src/components/CurrentDirectoryControl';
//=============================================================================
let root: Root;
let host: HTMLDivElement;
async function flush(): Promise<void> {
  await act(async () => {
    await Promise.resolve();
  });
}
function key(target: HTMLElement, value: string): void {
  act(() => target.dispatchEvent(new KeyboardEvent('keydown', { key: value, bubbles: true })));
}
//=============================================================================
beforeEach(() => {
  mocks.state.cwd = '/workspace';
  mocks.state.recentDirectories = ['/workspace', '/tmp'];
  mocks.changeCurrentDirectory.mockResolvedValue({
    cwd: '/tmp',
    separator: '/',
    recentDirectories: ['/tmp', '/workspace'],
  });
  mocks.refreshCurrentDirectory.mockResolvedValue(mocks.state);
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
//=============================================================================
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.clearAllMocks();
});
//=============================================================================
describe('CurrentDirectoryControl', () => {
  it('refreshes on mount and opens the native directory picker', async () => {
    await act(async () => root.render(<CurrentDirectoryControl busy={false} />));
    await flush();

    expect(mocks.refreshCurrentDirectory).toHaveBeenCalledOnce();
    const picker = host.querySelector<HTMLButtonElement>('[aria-label="Choose current directory"]');
    expect(picker).toBeTruthy();
    act(() => picker!.click());
    expect(mocks.openDesktopPicker).toHaveBeenCalledWith('directory');
  });

  it('chooses a recent directory with the keyboard and reports the result', async () => {
    await act(async () => root.render(<CurrentDirectoryControl busy={false} />));
    const input = host.querySelector<HTMLInputElement>('[role="combobox"]');
    expect(input).toBeTruthy();

    key(input!, 'ArrowDown');
    expect(host.querySelector('[role="listbox"]')?.textContent).toContain('/tmp');
    key(input!, 'ArrowDown');
    key(input!, 'Enter');
    await flush();

    expect(mocks.changeCurrentDirectory).toHaveBeenCalledWith('/tmp');
    expect(mocks.showStatusMessage).toHaveBeenCalledWith('Current directory: /tmp');
  });

  it('restores the current path and reports an unavailable directory', async () => {
    mocks.changeCurrentDirectory.mockRejectedValueOnce(new Error('missing'));
    await act(async () => root.render(<CurrentDirectoryControl busy={false} />));
    const input = host.querySelector<HTMLInputElement>('[role="combobox"]');
    expect(input).toBeTruthy();
    act(() => {
      const setter = Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')?.set;
      setter?.call(input, '/missing');
      input!.dispatchEvent(new Event('input', { bubbles: true }));
      input!.dispatchEvent(new Event('change', { bubbles: true }));
    });
    key(input!, 'Enter');
    await flush();

    expect(input!.value).toBe('/workspace');
    expect(mocks.showStatusMessage).toHaveBeenCalledWith('Directory does not exist');
  });

  it('disables all controls while the host is busy', async () => {
    await act(async () => root.render(<CurrentDirectoryControl busy />));
    expect(host.querySelectorAll<HTMLButtonElement>('button:disabled')).toHaveLength(2);
    expect(host.querySelector<HTMLInputElement>('[role="combobox"]')?.disabled).toBe(true);
  });
});
//=============================================================================
