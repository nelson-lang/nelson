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
const mocks = vi.hoisted(() => ({ renderToString: vi.fn() }));
//=============================================================================
vi.mock('katex', () => ({ default: { renderToString: mocks.renderToString } }));
vi.mock('../../src/i18n', () => ({ t: (text: string) => text }));
import { CompletionPopup } from '../../src/console/CompletionPopup';
import { EquationCell } from '../../src/notebook/blocks/EquationCell';
//=============================================================================
let host: HTMLDivElement;
let root: Root;
async function flush(): Promise<void> {
  await act(async () => {
    await new Promise((resolve) => setTimeout(resolve, 0));
  });
}
function setText(input: HTMLTextAreaElement, value: string): void {
  Object.getOwnPropertyDescriptor(HTMLTextAreaElement.prototype, 'value')?.set?.call(input, value);
  act(() => input.dispatchEvent(new Event('change', { bubbles: true })));
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) =>
    window.setTimeout(() => callback(performance.now()), 0)
  );
  mocks.renderToString.mockImplementation((latex: string) => `<math>${latex}</math>`);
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
describe('EquationCell', () => {
  it('edits a formula from the palette and persists the completed value', async () => {
    const updateBlock = vi.fn();
    const block = { props: { latex: 'x' } };
    await act(async () => root.render(<EquationCell block={block} editor={{ updateBlock }} />));
    const preview = host.querySelector<HTMLElement>('.nls-equation-render')!;
    expect(preview.innerHTML).toContain('<math>x</math>');
    act(() => preview.dispatchEvent(new MouseEvent('dblclick', { bubbles: true })));

    const input = host.querySelector<HTMLTextAreaElement>('.nls-equation-input')!;
    input.setSelectionRange(1, 1);
    act(() =>
      Array.from(host.querySelectorAll('button'))
        .find((item) => item.textContent === '√')!
        .click()
    );
    await flush();
    expect(input.value).toBe('x\\sqrt{}');
    setText(input, 'y^2');
    act(() =>
      Array.from(host.querySelectorAll('button'))
        .find((item) => item.textContent === 'Done')!
        .click()
    );
    expect(updateBlock).toHaveBeenCalledWith(block, { props: { latex: 'y^2' } });
    expect(host.querySelector('.nls-equation-input')).toBeNull();
  });

  it('falls back to the source when rendering fails and cancels draft edits', async () => {
    mocks.renderToString.mockImplementationOnce(() => {
      throw new Error('invalid formula');
    });
    const updateBlock = vi.fn();
    await act(async () =>
      root.render(<EquationCell block={{ props: { latex: '\\bad' } }} editor={{ updateBlock }} />)
    );
    expect(host.querySelector('.nls-equation-render')!.textContent).toBe('\\bad');
    act(() =>
      host
        .querySelector<HTMLElement>('.nls-equation-render')!
        .dispatchEvent(new MouseEvent('dblclick', { bubbles: true }))
    );
    act(() =>
      Array.from(host.querySelectorAll('button'))
        .find((item) => item.textContent === 'Cancel')!
        .click()
    );
    expect(updateBlock).not.toHaveBeenCalled();
  });
});
//=============================================================================
describe('CompletionPopup', () => {
  it('renders in the shell portal and accepts the clicked completion', async () => {
    const shell = document.createElement('div');
    shell.className = 'nelson-shell';
    document.body.appendChild(shell);
    const accept = vi.fn();
    await act(async () => root.render(<CompletionPopup popup={null} onAccept={accept} />));
    expect(shell.childElementCount).toBe(0);

    await act(async () =>
      root.render(
        <CompletionPopup
          popup={{
            items: [
              { text: 'plot', kind: 'function' },
              { text: 'points', kind: 'variable' },
            ],
            sel: 1,
            prefix: 'pl',
            anchor: { left: 11, bottom: 22, maxHeight: 33 },
          }}
          onAccept={accept}
        />
      )
    );
    const entries = shell.querySelectorAll<HTMLElement>('.console-popup__item');
    expect(entries).toHaveLength(2);
    expect(entries[1]!.className).toContain('sel');
    const event = new MouseEvent('mousedown', { bubbles: true, cancelable: true });
    act(() => entries[0]!.dispatchEvent(event));
    expect(event.defaultPrevented).toBe(true);
    expect(accept).toHaveBeenCalledWith({ text: 'plot', kind: 'function' }, 'pl');
    shell.remove();
  });
});
//=============================================================================
