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
import { PromptHost, webConfirm, webPrompt } from '../../src/components/PromptHost';
//=============================================================================
let host: HTMLDivElement;
let root: Root;
function setInput(input: HTMLInputElement, value: string): void {
  Object.getOwnPropertyDescriptor(HTMLInputElement.prototype, 'value')?.set?.call(input, value);
  act(() => input.dispatchEvent(new Event('change', { bubbles: true })));
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.unstubAllGlobals();
});
//=============================================================================
describe('PromptHost', () => {
  it('cancels requests when no host is mounted', async () => {
    await expect(webPrompt('Name')).resolves.toBeNull();
    await expect(webConfirm('Proceed?')).resolves.toBe(false);
  });

  it('accepts prompt text through Enter and cancels it through Escape or the overlay', async () => {
    await act(async () => root.render(<PromptHost />));
    const accepted = webPrompt('Name', 'Allan');
    await act(async () => await Promise.resolve());
    const input = host.querySelector<HTMLInputElement>('input')!;
    expect(input.value).toBe('Allan');
    setInput(input, 'Nelson');
    act(() =>
      host
        .querySelector<HTMLElement>('[role="dialog"]')!
        .dispatchEvent(
          new KeyboardEvent('keydown', { key: 'Enter', bubbles: true, cancelable: true })
        )
    );
    await expect(accepted).resolves.toBe('Nelson');

    const escaped = webPrompt('Other');
    await act(async () => await Promise.resolve());
    act(() =>
      host
        .querySelector<HTMLElement>('[role="dialog"]')!
        .dispatchEvent(
          new KeyboardEvent('keydown', { key: 'Escape', bubbles: true, cancelable: true })
        )
    );
    await expect(escaped).resolves.toBeNull();

    const overlay = webPrompt('Overlay');
    await act(async () => await Promise.resolve());
    act(() =>
      host
        .querySelector<HTMLElement>('.dialog-overlay')!
        .dispatchEvent(new MouseEvent('mousedown', { bubbles: true }))
    );
    await expect(overlay).resolves.toBeNull();
  });

  it('uses custom confirm labels, danger styling and replaces a pending prompt', async () => {
    await act(async () => root.render(<PromptHost />));
    const replaced = webPrompt('First');
    const confirmed = webConfirm('Delete?', {
      okLabel: 'Delete',
      cancelLabel: 'Keep',
      danger: true,
    });
    await act(async () => await Promise.resolve());
    await expect(replaced).resolves.toBeNull();
    expect(host.textContent).toContain('Delete?');
    expect(host.textContent).toContain('Keep');
    const accept = host.querySelector<HTMLButtonElement>('.dialog-btn--default')!;
    expect(accept.className).toContain('dialog-btn--danger');
    act(() => accept.click());
    await expect(confirmed).resolves.toBe(true);
  });
});
//=============================================================================
