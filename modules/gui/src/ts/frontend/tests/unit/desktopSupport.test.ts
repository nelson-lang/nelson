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
import { textareaCaretPosition } from '../../src/console/textareaCaret';
import {
  exportConsoleHtml,
  printConsole,
  selectElementContents,
} from '../../src/console/transcriptActions';
//=============================================================================
const mocks = vi.hoisted(() => ({
  closeDesktopPanel: vi.fn(),
  expandGroup: vi.fn(),
  isGroupCollapsed: vi.fn(),
  rpc: vi.fn(),
  toggleGroupCollapsed: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/desktop/collapse', () => ({
  expandGroup: mocks.expandGroup,
  isGroupCollapsed: mocks.isGroupCollapsed,
  toggleGroupCollapsed: mocks.toggleGroupCollapsed,
}));
vi.mock('../../src/desktop/desktop', () => ({ closeDesktopPanel: mocks.closeDesktopPanel }));
vi.mock('../../src/rpc/client', () => ({ rpc: mocks.rpc }));
vi.mock('../../src/i18n', () => ({ t: (text: string) => text }));
import {
  movePanel,
  panelActionItems,
  panelCanClose,
  togglePanelFloating,
} from '../../src/desktop/panelActions';
//=============================================================================
function group(id: string, left: number, right: number, bottom: number, type = 'grid') {
  return {
    api: { location: { type } },
    element: { getBoundingClientRect: () => ({ bottom, left, right }) },
    id,
  };
}
function panel(location = 'grid') {
  const currentGroup = group('current', 20, 80, 60, location);
  return {
    api: { location: { type: location }, moveTo: vi.fn() },
    group: currentGroup,
    id: 'files',
  };
}
async function flush(): Promise<void> {
  await Promise.resolve();
  await Promise.resolve();
}
//=============================================================================
beforeEach(() => {
  mocks.isGroupCollapsed.mockReturnValue(true);
  mocks.rpc.mockResolvedValue({ mode: 'auto' });
});
afterEach(() => {
  vi.clearAllMocks();
  vi.restoreAllMocks();
  vi.resetModules();
});
//=============================================================================
describe('console support actions', () => {
  it('locates a textarea caret with safe offsets and wrap-aware mirrored styles', () => {
    const textarea = document.createElement('textarea');
    textarea.value = 'abc';
    textarea.wrap = 'off';
    textarea.scrollLeft = 7;
    textarea.scrollTop = 9;
    vi.spyOn(textarea, 'getBoundingClientRect').mockReturnValue({
      bottom: 50,
      height: 30,
      left: 11,
      right: 91,
      top: 20,
      width: 80,
      x: 11,
      y: 20,
      toJSON: () => ({}),
    });
    const spanBounds = vi
      .spyOn(HTMLSpanElement.prototype, 'getBoundingClientRect')
      .mockReturnValue({
        bottom: 44,
        height: 1,
        left: 42,
        right: 43,
        top: 43,
        width: 1,
        x: 42,
        y: 43,
        toJSON: () => ({}),
      });
    expect(textareaCaretPosition(textarea, 99)).toEqual({ left: 42, top: 43 });
    expect(spanBounds).toHaveBeenCalledOnce();
    expect(document.querySelector('[aria-hidden="true"]')).toBeNull();
  });

  it('selects, exports and prints a transcript without transient controls', () => {
    const transcript = document.createElement('div');
    transcript.innerHTML =
      '<span>result</span><div class="console-input-stack">input</div><div class="console-measure">measure</div>';
    document.body.appendChild(transcript);
    selectElementContents(transcript);
    expect(window.getSelection()?.toString()).toContain('result');

    const url = vi.spyOn(URL, 'createObjectURL').mockReturnValue('blob:transcript');
    const revoke = vi.spyOn(URL, 'revokeObjectURL').mockImplementation(() => undefined);
    const click = vi
      .spyOn(HTMLAnchorElement.prototype, 'click')
      .mockImplementation(() => undefined);
    exportConsoleHtml(transcript);
    expect(url).toHaveBeenCalledOnce();
    expect(click).toHaveBeenCalledOnce();
    expect(revoke).toHaveBeenCalledWith('blob:transcript');

    vi.spyOn(window, 'open').mockReturnValue(null);
    printConsole(transcript);
    const popup = { document: { close: vi.fn(), write: vi.fn() } } as unknown as Window;
    vi.spyOn(window, 'open').mockReturnValue(popup);
    printConsole(transcript);
    expect(popup.document.write).toHaveBeenCalledWith(
      expect.not.stringContaining('console-input-stack')
    );
    expect(popup.document.close).toHaveBeenCalledOnce();
    transcript.remove();
  });
});
//=============================================================================
describe('panel actions', () => {
  it('floats, redocks, moves and exposes actions appropriate to a panel', () => {
    const item = panel();
    const left = group('left', 0, 10, 80);
    const right = group('right', 100, 180, 40);
    const api = { addFloatingGroup: vi.fn(), groups: [item.group, left, right] };
    expect(panelCanClose(item as never)).toBe(true);
    expect(panelCanClose({ ...item, id: 'console' } as never)).toBe(false);

    togglePanelFloating(item as never, api as never);
    expect(mocks.expandGroup).toHaveBeenCalledWith(item.group);
    expect(api.addFloatingGroup).toHaveBeenCalledWith(item, {
      height: 520,
      width: 640,
      x: 60,
      y: 60,
    });
    item.api.location.type = 'floating';
    item.group.api.location.type = 'floating';
    togglePanelFloating(item as never, api as never);
    expect(item.api.moveTo).toHaveBeenCalledWith({ group: left });

    item.api.location.type = 'grid';
    item.group.api.location.type = 'grid';
    movePanel(item as never, api as never, 'right');
    expect(item.api.moveTo).toHaveBeenCalledWith({ group: right, position: 'right' });
    const actions = panelActionItems(item as never, api as never);
    expect(actions.map((action) => ('label' in action ? action.label : '|'))).toEqual([
      'Expand panel',
      'Float panel',
      'Move Left',
      'Move Right',
      'Move Bottom',
      '|',
      'Close panel',
    ]);
    actions.forEach((action) => ('onClick' in action ? action.onClick() : undefined));
    expect(mocks.toggleGroupCollapsed).toHaveBeenCalledWith(item.group);
    expect(mocks.closeDesktopPanel).toHaveBeenCalledWith(item);
  });
});
//=============================================================================
describe('assistant permission mode', () => {
  it('loads the engine mode, notifies subscribers, ignores repeats and persists changes', async () => {
    const { getPermissionMode, setPermissionMode, subscribePermissionMode } = await import(
      '../../src/desktop/permissionMode'
    );
    const seen: string[] = [];
    const unsubscribe = subscribePermissionMode((mode) => seen.push(mode));
    await flush();
    expect(getPermissionMode()).toBe('auto');
    expect(seen).toEqual(['auto']);

    setPermissionMode('auto');
    setPermissionMode('full');
    expect(getPermissionMode()).toBe('full');
    expect(seen).toEqual(['auto', 'full']);
    expect(mocks.rpc).toHaveBeenCalledWith('assistant.setPermissionMode', { mode: 'full' });
    unsubscribe();
  });
});
//=============================================================================
