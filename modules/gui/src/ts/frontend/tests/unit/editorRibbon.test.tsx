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
import { EditorRibbon, type RibbonGroupDef } from '../../src/panels/EditorRibbon';
//=============================================================================
vi.mock('../../src/components/DesktopIcon', () => ({ DesktopIcon: () => <span /> }));
vi.mock('../../src/i18n', () => ({ t: (text: string) => text }));
//=============================================================================
let root: Root;
let host: HTMLDivElement;
let action: ReturnType<typeof vi.fn>;
const groups = (count: number): RibbonGroupDef[] =>
  Array.from({ length: count }, (_value, index) => ({
    id: `group-${index}`,
    label: `Group ${index + 1}`,
    priority: index,
    actions: [{ key: `run-${index}`, label: `Run ${index + 1}`, onClick: action }],
  }));
async function flush(): Promise<void> {
  for (let i = 0; i < 4; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
function mouseDown(target: Element): void {
  act(() => target.dispatchEvent(new MouseEvent('mousedown', { bubbles: true })));
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  vi.stubGlobal(
    'ResizeObserver',
    class {
      observe(): void {}
      disconnect(): void {}
    }
  );
  vi.spyOn(window, 'requestAnimationFrame').mockImplementation((callback) => {
    callback(performance.now());
    return 1;
  });
  vi.spyOn(window, 'cancelAnimationFrame').mockImplementation(() => undefined);
  vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function () {
    const state = (this as HTMLElement).dataset.state;
    return { width: state === 'collapsed' ? 60 : 140 } as DOMRect;
  });
  action = vi.fn();
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
//=============================================================================
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
});
//=============================================================================
describe('EditorRibbon', () => {
  it('collapses a group into a menu when the panel is narrow', async () => {
    vi.spyOn(HTMLElement.prototype, 'clientWidth', 'get').mockReturnValue(110);
    await act(async () => root.render(<EditorRibbon groups={groups(1)} />));
    await flush();

    const collapsed = host.querySelector('.editor-ribbon__collapsed-btn')!;
    expect(collapsed.textContent).toContain('Group 1');
    mouseDown(collapsed);
    const item = host.querySelector('.editor-ribbon__popup-item')!;
    expect(item.textContent).toContain('Run 1');
    act(() => item.dispatchEvent(new MouseEvent('click', { bubbles: true })));
    expect(action).toHaveBeenCalledOnce();
    expect(host.querySelector('.editor-ribbon__popup')).toBeNull();
  });

  it('moves lower-priority groups into the overflow menu when collapsed groups do not fit', async () => {
    vi.spyOn(HTMLElement.prototype, 'clientWidth', 'get').mockReturnValue(60);
    await act(async () => root.render(<EditorRibbon groups={groups(2)} />));
    await flush();

    const overflow = host.querySelector('.editor-ribbon__overflow .editor-ribbon__collapsed-btn')!;
    mouseDown(overflow);
    expect(host.textContent).toContain('Group 1');
    expect(host.textContent).toContain('Run 1');
    const item = host.querySelector('.editor-ribbon__popup-item')!;
    act(() => item.dispatchEvent(new MouseEvent('click', { bubbles: true })));
    expect(action).toHaveBeenCalledOnce();
  });
});
//=============================================================================
