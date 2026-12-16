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
const mocks = vi.hoisted(() => ({ rpc: vi.fn(), openEditor: vi.fn() }));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({ rpc: mocks.rpc }));
vi.mock('../../src/desktop/desktop', () => ({ openEditor: mocks.openEditor }));
vi.mock('../../src/components/DesktopIcon', () => ({ DesktopIcon: () => <span /> }));
vi.mock('../../src/i18n', () => ({
  t: (text: string) => text,
  tf: (text: string, ...values: unknown[]) =>
    values.reduce((current, value, index) => current.replace(`%${index + 1}`, String(value)), text),
}));
import { ProfilerPanel } from '../../src/panels/ProfilerPanel';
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
function button(label: string): HTMLButtonElement {
  const found = Array.from(host.querySelectorAll('button')).find(
    (item) => item.textContent?.trim() === label
  );
  expect(found).toBeTruthy();
  return found!;
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  mocks.rpc.mockImplementation((method: string) => {
    if (method === 'profile.info') {
      return Promise.resolve({
        on: false,
        rows: [
          { function: 'slow', file: '/work/slow.m', line: 8, calls: 2, total: 2.5, perCall: 1.25 },
          { function: 'fast', file: '', line: 0, calls: 4, total: 0.2, perCall: 0.05 },
        ],
      });
    }
    if (method === 'profile.control') return Promise.resolve({ on: true });
    if (method === 'fs.list')
      return Promise.resolve({
        cwd: '/reports',
        entries: [{ path: '/reports/sub', name: 'sub', isDir: true }],
      });
    if (method === 'profile.export')
      return Promise.resolve({ path: '/reports/profile_result', url: 'https://report.test' });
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
describe('ProfilerPanel', () => {
  it('loads and sorts profiling rows and opens their source location', async () => {
    await act(async () => root.render(<ProfilerPanel />));
    await flush();

    expect(host.textContent).toContain('slow');
    expect(host.textContent).toContain('slow.m');
    const row = host.querySelector('tbody tr.profiler__row--file')!;
    act(() => row.dispatchEvent(new MouseEvent('dblclick', { bubbles: true })));
    expect(mocks.openEditor).toHaveBeenCalledWith('/work/slow.m', 8);

    act(() =>
      host
        .querySelectorAll('th.profiler__sortable')[0]!
        .dispatchEvent(new MouseEvent('click', { bubbles: true }))
    );
    expect(host.querySelector('tbody tr')?.textContent).toContain('fast');
  });

  it('starts profiling and exports a stopped profile to a selected directory', async () => {
    const open = vi.spyOn(window, 'open').mockReturnValue(null);
    await act(async () => root.render(<ProfilerPanel />));
    await flush();

    act(() => button('Start').click());
    await flush();
    expect(mocks.rpc).toHaveBeenCalledWith('profile.control', { action: 'on' });

    await act(async () => root.unmount());
    host.remove();
    host = document.createElement('div');
    document.body.appendChild(host);
    root = createRoot(host);
    await act(async () => root.render(<ProfilerPanel />));
    await flush();

    act(() => button('Export').click());
    await flush();
    expect(host.textContent).toContain('Export Profiler Report');
    const exportButton = Array.from(host.querySelectorAll('button')).find(
      (item) =>
        item.textContent?.trim() === 'Export' && item.classList.contains('dialog-btn--default')
    );
    act(() => exportButton!.click());
    await flush();
    expect(mocks.rpc).toHaveBeenCalledWith('profile.export', { path: '/reports/profile_result' });
    expect(open).toHaveBeenCalledWith('https://report.test', '_blank', 'noopener');
  });
});
//=============================================================================
