//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { act, type ReactNode } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
const mocks = vi.hoisted(() => ({
  openNotebook: vi.fn(),
  rpc: vi.fn(),
  sendNotebookCommand: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/console/richContent', () => ({
  renderRichHtml: (html: string) => {
    const node = document.createElement('span');
    node.textContent = html;
    return node;
  },
}));
vi.mock('../../src/components/MenuBar', () => ({
  MenuItem: ({
    name,
    label,
    open,
    setOpen,
    children,
  }: {
    name: string;
    label: string;
    open: string | null;
    setOpen: (name: string | null) => void;
    children: ReactNode;
  }) => (
    <div className="menubar__item" data-menu={name}>
      <button onClick={() => setOpen(open === name ? null : name)}>{label}</button>
      {open === name ? <div role="menu">{children}</div> : null}
    </div>
  ),
}));
vi.mock('../../src/components/useMenuDismiss', () => ({ useMenuDismiss: () => undefined }));
vi.mock('../../src/desktop/desktop', () => ({ openNotebook: mocks.openNotebook }));
vi.mock('../../src/notebook/commands', () => ({ sendNotebookCommand: mocks.sendNotebookCommand }));
vi.mock('../../src/rpc/client', () => ({ rpc: mocks.rpc }));
vi.mock('../../src/i18n', () => ({ t: (text: string) => text }));
//=============================================================================
import { NotebookMenuBar } from '../../src/components/NotebookMenuBar';
import { RichBlock, TextSegment } from '../../src/panels/ConsoleSegments';
import { FigureInspectorResize } from '../../src/panels/FigureInspectorResize';
//=============================================================================
let host: HTMLDivElement;
let root: Root;
function pointer(type: string, properties: Record<string, number>): Event {
  return Object.assign(new Event(type, { bubbles: true, cancelable: true }), properties);
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  mocks.openNotebook.mockReset();
  mocks.rpc.mockResolvedValue({});
  mocks.sendNotebookCommand.mockReset();
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});
//=============================================================================
describe('remaining small red components', () => {
  it('clamps keyboard and pointer resize gestures and disposes a completed drag', async () => {
    const change = vi.fn();
    await act(async () => root.render(<FigureInspectorResize width={300} onChange={change} />));
    const separator = host.querySelector<HTMLElement>('[role="separator"]')!;
    act(() =>
      separator.dispatchEvent(
        new KeyboardEvent('keydown', { key: 'ArrowLeft', bubbles: true, cancelable: true })
      )
    );
    act(() =>
      separator.dispatchEvent(
        new KeyboardEvent('keydown', { key: 'ArrowRight', bubbles: true, cancelable: true })
      )
    );
    act(() =>
      separator.dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true }))
    );
    expect(change).toHaveBeenNthCalledWith(1, 310);
    expect(change).toHaveBeenNthCalledWith(2, 290);

    act(() => separator.dispatchEvent(pointer('pointerdown', { button: 1, clientX: 100 })));
    expect(change).toHaveBeenCalledTimes(2);
    act(() => separator.dispatchEvent(pointer('pointerdown', { button: 0, clientX: 100 })));
    act(() => window.dispatchEvent(pointer('pointermove', { clientX: 130 })));
    expect(change).toHaveBeenLastCalledWith(270);
    act(() => window.dispatchEvent(pointer('pointerup', {})));
    act(() => window.dispatchEvent(pointer('pointermove', { clientX: 140 })));
    expect(change).toHaveBeenCalledTimes(3);
  });

  it('renders transcript lines, highlight/link behavior, tails and rich content', async () => {
    const follow = vi.fn();
    await act(async () =>
      root.render(
        <>
          <TextSegment
            lines={[
              [],
              [
                {
                  text: 'Plot plot',
                  style: { fg: 'red', bg: 'black', bold: true },
                  link: 'help:plot',
                },
              ],
            ]}
            highlight="plot"
            onLink={follow}
            tail={<input aria-label="prompt" />}
          />
          <RichBlock html="<b>one</b>" />
        </>
      )
    );
    expect(host.querySelectorAll('.console-line')).toHaveLength(2);
    expect(host.querySelector('.console-line')?.textContent).toBe('\u00a0');
    expect(host.querySelectorAll('.console-find')).toHaveLength(2);
    expect(host.querySelector('.console-line--active input')).not.toBeNull();
    act(() =>
      host
        .querySelector<HTMLAnchorElement>('.console-link')!
        .dispatchEvent(new MouseEvent('click', { bubbles: true, cancelable: true }))
    );
    expect(follow).toHaveBeenCalledWith('help:plot');
    expect(host.querySelector('.console-rich')?.textContent).toBe('<b>one</b>');

    await act(async () => root.render(<RichBlock html="<i>two</i>" />));
    expect(host.querySelector('.console-rich')?.textContent).toBe('<i>two</i>');
  });

  it('routes notebook menu commands, help and keyboard menu switching', async () => {
    const about = vi.fn();
    window.addEventListener('nelson-webview.open-about', about);
    await act(async () => root.render(<NotebookMenuBar />));
    const file = host.querySelector<HTMLButtonElement>('[data-menu="file"] > button')!;
    const help = host.querySelector<HTMLButtonElement>('[data-menu="help"] > button')!;
    act(() => file.click());
    act(() =>
      Array.from(host.querySelectorAll<HTMLButtonElement>('[role="menuitem"]'))
        .find((button) => button.textContent === 'New Notebook')!
        .click()
    );
    expect(mocks.openNotebook).toHaveBeenCalledOnce();

    act(() => file.click());
    act(() =>
      Array.from(host.querySelectorAll<HTMLButtonElement>('[role="menuitem"]'))
        .find((button) => button.textContent === 'Open…')!
        .click()
    );
    expect(mocks.sendNotebookCommand).toHaveBeenCalledWith('open');

    act(() => file.click());
    act(() =>
      host
        .querySelector<HTMLElement>('.menubar')!
        .dispatchEvent(
          new KeyboardEvent('keydown', { key: 'ArrowRight', bubbles: true, cancelable: true })
        )
    );
    expect(host.querySelector('[data-menu="help"]')?.textContent).toContain(
      'Notebook Documentation'
    );
    act(() =>
      Array.from(host.querySelectorAll<HTMLButtonElement>('[role="menuitem"]'))
        .find((button) => button.textContent === 'Notebook Documentation')!
        .click()
    );
    expect(mocks.rpc).toHaveBeenCalledWith('term.input', { line: "doc('notebook')" });

    act(() => help.click());
    act(() =>
      Array.from(host.querySelectorAll<HTMLButtonElement>('[role="menuitem"]'))
        .find((button) => button.textContent === 'About Nelson')!
        .click()
    );
    expect(about).toHaveBeenCalledOnce();
    window.removeEventListener('nelson-webview.open-about', about);
  });
});
//=============================================================================
