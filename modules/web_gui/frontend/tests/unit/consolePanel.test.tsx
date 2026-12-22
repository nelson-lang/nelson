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
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { createRoot, type Root } from 'react-dom/client';
import { ConsolePanel } from '../../src/panels/ConsolePanel';
import { sendToConsoleInput } from '../../src/desktop/consoleBus';
//=============================================================================
type Call = (name: string, payload: string) => Promise<string>;
const g = window as unknown as { webui?: { call: Call } };
const mounted: Array<{ root: Root; host: HTMLDivElement }> = [];
let promptToken = 0;
let submittedLines: string[] = [];
let inputResponses: Array<{ id: number; value: string }> = [];
function installBackend(): void {
  g.webui = {
    call: async (_name, payload) => {
      const request = JSON.parse(payload) as {
        id: number;
        method: string;
        params?: { id?: number; line?: string; value?: string };
      };
      if (request.method === 'term.input') {
        submittedLines.push(request.params?.line ?? '');
        const token = ++promptToken;
        window.setTimeout(() => {
          if (request.params?.line?.trim() === 'clc') {
            window.__nelsonPush?.('term.clear', '{}');
          }
          window.__nelsonPush?.('term.prompt', JSON.stringify({ prompt: '>> ', token }));
        }, 0);
      }
      if (request.method === 'term.inputResponse') {
        inputResponses.push({
          id: request.params?.id ?? -1,
          value: request.params?.value ?? '',
        });
      }
      const result =
        request.method === 'ping'
          ? { backend: 'test', version: '0' }
          : request.method === 'term.sync'
            ? { prompt: '>> ' }
            : request.method === 'history.list'
              ? { entries: [] }
              : {};
      return JSON.stringify({ id: request.id, result });
    },
  };
}
//=============================================================================
async function flush(): Promise<void> {
  for (let i = 0; i < 6; i += 1) {
    await act(async () => {
      await new Promise((resolve) => setTimeout(resolve, 0));
    });
  }
}
//=============================================================================
async function renderConsole(): Promise<HTMLDivElement> {
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  mounted.push({ root, host });
  await act(async () => root.render(<ConsolePanel />));
  await flush();
  return host;
}
//=============================================================================
beforeEach(() => {
  promptToken = 0;
  submittedLines = [];
  inputResponses = [];
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  vi.stubGlobal(
    'ResizeObserver',
    class {
      observe(): void {}
      disconnect(): void {}
    }
  );
  vi.spyOn(window, 'requestAnimationFrame').mockImplementation((cb) =>
    window.setTimeout(() => cb(performance.now()), 0)
  );
  vi.spyOn(window, 'cancelAnimationFrame').mockImplementation((id) => window.clearTimeout(id));
  installBackend();
});
//=============================================================================
afterEach(() => {
  for (const { root, host } of mounted.splice(0)) {
    act(() => root.unmount());
    host.remove();
  }
  window.getSelection()?.removeAllRanges();
  delete g.webui;
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
});
//=============================================================================
describe('ConsolePanel selection', () => {
  it('selects the command window transcript with Ctrl+A in the prompt', async () => {
    const host = await renderConsole();
    await act(async () => {
      window.__nelsonPush?.('term.output', JSON.stringify({ text: 'answer = 42\n' }));
    });
    await flush();

    const input = host.querySelector<HTMLTextAreaElement>('.console-input');
    expect(input).not.toBeNull();
    input!.focus();
    act(() => {
      input!.dispatchEvent(
        new KeyboardEvent('keydown', {
          key: 'a',
          ctrlKey: true,
          bubbles: true,
          cancelable: true,
        })
      );
    });

    expect(window.getSelection()?.toString()).toContain('answer = 42');
  });
});
//=============================================================================
describe('ConsolePanel prompt lifecycle', () => {
  it('returns focus to the prompt after a submitted command completes', async () => {
    const host = await renderConsole();
    const input = host.querySelector<HTMLTextAreaElement>('.console-input');
    expect(input).not.toBeNull();

    input!.focus();
    await act(async () => {
      sendToConsoleInput('disp(1)');
    });
    await act(async () => {
      input!.dispatchEvent(
        new KeyboardEvent('keydown', {
          key: 'Enter',
          bubbles: true,
          cancelable: true,
        })
      );
    });
    await flush();

    const nextInput = host.querySelector<HTMLTextAreaElement>('.console-input');
    expect(submittedLines).toContain('disp(1)');
    expect(document.activeElement).toBe(nextInput);
  });

  it('draws a prompt that arrives before the term.input reply', async () => {
    const host = await renderConsole();
    const previous = g.webui!.call;
    g.webui!.call = async (name, payload) => {
      const request = JSON.parse(payload) as { id: number; method: string };
      if (request.method === 'term.input') {
        // the engine stopped at a breakpoint before its reply travelled back
        window.__nelsonPush?.('term.prompt', JSON.stringify({ prompt: 'K>> ' }));
        return JSON.stringify({ id: request.id, result: { accepted: true } });
      }
      return previous(name, payload);
    };
    const input = host.querySelector<HTMLTextAreaElement>('.console-input');
    input!.focus();
    await act(async () => {
      sendToConsoleInput('b2b_dbg(2)');
    });
    await act(async () => {
      input!.dispatchEvent(
        new KeyboardEvent('keydown', {
          key: 'Enter',
          bubbles: true,
          cancelable: true,
        })
      );
    });
    await flush();

    const copy = host.cloneNode(true) as HTMLElement;
    copy.querySelectorAll('.console-input-stack').forEach((stack) => stack.remove());
    expect(copy.textContent).toContain('K>> ');
  });

  it('resets the transcript scroll when clc clears the command window', async () => {
    const host = await renderConsole();
    const transcript = host.querySelector<HTMLDivElement>('.console-host');
    const input = host.querySelector<HTMLTextAreaElement>('.console-input');
    expect(transcript).not.toBeNull();
    expect(input).not.toBeNull();

    await act(async () => {
      window.__nelsonPush?.('term.output', JSON.stringify({ text: `${'\n'.repeat(40)}bottom\n` }));
    });
    await flush();
    transcript!.scrollTop = 240;

    await act(async () => {
      window.__nelsonPush?.('term.clear', '{}');
      window.__nelsonPush?.('term.prompt', JSON.stringify({ prompt: '>> ', token: ++promptToken }));
    });
    await flush();

    expect(transcript!.scrollTop).toBe(0);
    expect(host.textContent).not.toContain('bottom');
  });

  it('completes a prompt and recalls matching command history', async () => {
    const previous = g.webui!.call;
    g.webui!.call = async (name, payload) => {
      const request = JSON.parse(payload) as {
        id: number;
        method: string;
        params?: { line?: string };
      };
      if (request.method === 'history.list') {
        return JSON.stringify({
          id: request.id,
          result: { entries: ['plot(x)', '%% marker', 'disp(1)'] },
        });
      }
      if (request.method === 'completion.request') {
        return JSON.stringify({ id: request.id, result: { prefix: 'plo', builtin: ['plot'] } });
      }
      return previous(name, payload);
    };
    const host = await renderConsole();
    const input = host.querySelector<HTMLTextAreaElement>('.console-input')!;
    Object.getOwnPropertyDescriptor(HTMLTextAreaElement.prototype, 'value')?.set?.call(
      input,
      'plo'
    );
    act(() => input.dispatchEvent(new Event('input', { bubbles: true })));
    act(() =>
      input.dispatchEvent(
        new KeyboardEvent('keydown', { key: 'Tab', bubbles: true, cancelable: true })
      )
    );
    await flush();
    expect(input.value).toBe('plot');

    Object.getOwnPropertyDescriptor(HTMLTextAreaElement.prototype, 'value')?.set?.call(input, '');
    act(() => input.dispatchEvent(new Event('input', { bubbles: true })));
    act(() =>
      input.dispatchEvent(
        new KeyboardEvent('keydown', { key: 'ArrowUp', bubbles: true, cancelable: true })
      )
    );
    await flush();
    expect(input.value).toBe('disp(1)');
  });

  it('navigates a completion popup and inserts its selected item', async () => {
    const previous = g.webui!.call;
    g.webui!.call = async (name, payload) => {
      const request = JSON.parse(payload) as { id: number; method: string };
      if (request.method === 'completion.request') {
        return JSON.stringify({
          id: request.id,
          result: { prefix: 'pl', builtin: ['plot'], variables: ['plane'] },
        });
      }
      return previous(name, payload);
    };
    const host = await renderConsole();
    const input = host.querySelector<HTMLTextAreaElement>('.console-input')!;
    Object.getOwnPropertyDescriptor(HTMLTextAreaElement.prototype, 'value')?.set?.call(input, 'pl');
    act(() => input.dispatchEvent(new Event('input', { bubbles: true })));
    act(() =>
      input.dispatchEvent(
        new KeyboardEvent('keydown', { key: 'Tab', bubbles: true, cancelable: true })
      )
    );
    await flush();
    expect(document.querySelectorAll('.console-popup__item')).toHaveLength(2);

    act(() =>
      input.dispatchEvent(
        new KeyboardEvent('keydown', { key: 'ArrowDown', bubbles: true, cancelable: true })
      )
    );
    act(() =>
      input.dispatchEvent(
        new KeyboardEvent('keydown', { key: 'Enter', bubbles: true, cancelable: true })
      )
    );
    await flush();

    expect(input.value).toBe('plot');
    expect(document.querySelector('.console-popup')).toBeNull();
  });

  it('returns input-request text to the engine instead of running a command', async () => {
    const host = await renderConsole();
    const input = host.querySelector<HTMLTextAreaElement>('.console-input')!;
    await act(async () => {
      window.__nelsonPush?.('term.inputRequest', JSON.stringify({ id: 17, prompt: 'Name: ' }));
    });
    await flush();

    Object.getOwnPropertyDescriptor(HTMLTextAreaElement.prototype, 'value')?.set?.call(
      input,
      'Nelson'
    );
    act(() => input.dispatchEvent(new Event('input', { bubbles: true })));
    act(() =>
      input.dispatchEvent(
        new KeyboardEvent('keydown', { key: 'Enter', bubbles: true, cancelable: true })
      )
    );
    await flush();

    expect(inputResponses).toEqual([{ id: 17, value: 'Nelson' }]);
    expect(submittedLines).toEqual([]);
    expect(host.textContent).toContain('Name: Nelson');
  });

  it('toggles wrapping and clears output through the context menu', async () => {
    const host = await renderConsole();
    const panel = host.querySelector<HTMLElement>('.console-panel')!;
    const transcript = host.querySelector<HTMLDivElement>('.console-host')!;
    await act(async () => {
      window.__nelsonPush?.('term.output', JSON.stringify({ text: 'to be cleared\n' }));
    });
    await flush();

    const openMenu = () =>
      act(() =>
        panel.dispatchEvent(
          new MouseEvent('contextmenu', {
            bubbles: true,
            cancelable: true,
            clientX: 20,
            clientY: 20,
          })
        )
      );
    const menuItem = (label: string) =>
      Array.from(document.querySelectorAll<HTMLElement>('.console-menu__item')).find((item) =>
        item.textContent?.includes(label)
      );

    openMenu();
    act(() =>
      menuItem('Wrap lines')?.dispatchEvent(new MouseEvent('mousedown', { bubbles: true }))
    );
    await flush();
    expect(transcript.classList).toContain('console-host--nowrap');

    openMenu();
    act(() => menuItem('Clear')?.dispatchEvent(new MouseEvent('mousedown', { bubbles: true })));
    await flush();
    expect(host.textContent).not.toContain('to be cleared');
  });
});
//=============================================================================
