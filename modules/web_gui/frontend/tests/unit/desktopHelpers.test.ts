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
  ensurePanel: vi.fn(),
  openEditor: vi.fn(),
  rpc: vi.fn(),
  subscribe: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/desktop/webTools', () => ({ subscribeToolEvents: mocks.subscribe }));
vi.mock('../../src/desktop/desktop', () => ({
  ensureCorePanel: mocks.ensurePanel,
  openEditor: mocks.openEditor,
}));
vi.mock('../../src/editor/debugDecorations', () => ({
  samePath: (left: string, right: string) => left === right,
}));
vi.mock('../../src/rpc/client', () => ({ rpc: mocks.rpc }));
import { loadAssistantHistory } from '../../src/desktop/assistantHistory';
import { nelsonStringLiteral } from '../../src/desktop/commands';
import {
  installEditorInsertRouter,
  takePendingFileInsertFor,
} from '../../src/desktop/editorInsertRouter';
import { handleMenuKeyDown } from '../../src/desktop/menuKeyboard';
import { installShowPanelRouter } from '../../src/desktop/showPanelRouter';
//=============================================================================
beforeEach(() => {
  mocks.rpc.mockResolvedValue({ turns: [] });
});
afterEach(() => {
  vi.clearAllMocks();
});
//=============================================================================
describe('desktop helper modules', () => {
  it('quotes command strings and loads only valid assistant history turns', async () => {
    expect(nelsonStringLiteral("O'Neil")).toBe("'O''Neil'");
    mocks.rpc.mockResolvedValue({
      turns: [
        { role: 'user', text: 'hello' },
        { role: 'assistant', text: 'answer' },
        { role: 'system', text: 'skip' },
        { role: 'user', text: 1 },
      ],
    });
    await expect(loadAssistantHistory()).resolves.toEqual([
      { role: 'user', text: 'hello' },
      { role: 'assistant', text: 'answer' },
    ]);
    mocks.rpc.mockRejectedValueOnce(new Error('offline'));
    await expect(loadAssistantHistory()).resolves.toEqual([]);
  });

  it('moves focus between enabled menu buttons and closes on Escape', () => {
    const menu = document.createElement('div');
    const first = document.createElement('button');
    const disabled = document.createElement('button');
    const last = document.createElement('button');
    disabled.disabled = true;
    menu.append(first, disabled, last);
    document.body.appendChild(menu);
    last.focus();
    const close = vi.fn();
    const arrow = new KeyboardEvent('keydown', {
      key: 'ArrowDown',
      bubbles: true,
      cancelable: true,
    });
    Object.defineProperty(arrow, 'currentTarget', { value: menu });
    handleMenuKeyDown(arrow as unknown as React.KeyboardEvent<HTMLElement>, close);
    expect(document.activeElement).toBe(first);
    const escape = new KeyboardEvent('keydown', { key: 'Escape', bubbles: true, cancelable: true });
    Object.defineProperty(escape, 'currentTarget', { value: menu });
    handleMenuKeyDown(escape as unknown as React.KeyboardEvent<HTMLElement>, close);
    expect(close).toHaveBeenCalledOnce();

    first.focus();
    for (const [key, expected] of [
      ['ArrowUp', last],
      ['Home', first],
      ['End', last],
    ] as const) {
      const event = new KeyboardEvent('keydown', { key, bubbles: true, cancelable: true });
      Object.defineProperty(event, 'currentTarget', { value: menu });
      handleMenuKeyDown(event as unknown as React.KeyboardEvent<HTMLElement>, close);
      expect(document.activeElement).toBe(expected);
    }
    const ignored = new KeyboardEvent('keydown', { key: 'Tab', bubbles: true, cancelable: true });
    Object.defineProperty(ignored, 'currentTarget', { value: menu });
    handleMenuKeyDown(ignored as unknown as React.KeyboardEvent<HTMLElement>, close);
    expect(ignored.defaultPrevented).toBe(false);

    const empty = document.createElement('div');
    const emptyEvent = new KeyboardEvent('keydown', { key: 'ArrowDown', bubbles: true });
    Object.defineProperty(emptyEvent, 'currentTarget', { value: empty });
    handleMenuKeyDown(emptyEvent as unknown as React.KeyboardEvent<HTMLElement>, close);
    menu.remove();
  });

  it('opens only trusted assistant panel requests and delivers file inserts once', async () => {
    const handlers: Array<(channel: string, raw: string) => void> = [];
    mocks.subscribe.mockImplementation(
      (_tool: string, handler: (channel: string, raw: string) => void) => {
        handlers.push(handler);
        return () => undefined;
      }
    );
    const insertEvent = vi.fn();
    window.addEventListener('nelson-webview.editor-insert', insertEvent);
    installShowPanelRouter();
    installEditorInsertRouter();
    expect(handlers).toHaveLength(2);
    handlers[0]('showPanel', JSON.stringify({ panel: 'profiler' }));
    handlers[0]('showPanel', JSON.stringify({ panel: 'unknown' }));
    handlers[1](
      'editorInsert',
      JSON.stringify({ filename: '/work/a.m', text: 'x = 1', replace: true })
    );
    await new Promise((resolve) => setTimeout(resolve, 0));
    expect(mocks.ensurePanel).toHaveBeenCalledWith('profiler');
    expect(mocks.openEditor).toHaveBeenCalledWith('/work/a.m');
    expect(insertEvent).toHaveBeenCalledOnce();
    expect(takePendingFileInsertFor('/other.m')).toBeNull();
    expect(takePendingFileInsertFor('/work/a.m')).toEqual({ text: 'x = 1', replace: true });
    expect(takePendingFileInsertFor('/work/a.m')).toBeNull();
    window.removeEventListener('nelson-webview.editor-insert', insertEvent);
  });
});
//=============================================================================
