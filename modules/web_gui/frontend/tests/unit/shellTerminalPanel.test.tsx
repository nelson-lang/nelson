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
interface TerminalProbe {
  emit(value: string): void;
  writes: string[];
  options: { theme?: unknown };
  viewport: HTMLDivElement;
  dispose: ReturnType<typeof vi.fn>;
}
const mocks = vi.hoisted(() => ({
  rpc: vi.fn(),
  schemeListener: undefined as ((scheme: 'light' | 'dark') => void) | undefined,
  terminals: [] as TerminalProbe[],
  fits: [] as ReturnType<typeof vi.fn>[],
}));
//=============================================================================
vi.mock('@xterm/xterm', () => ({
  Terminal: class {
    options: { theme?: unknown };
    writes: string[] = [];
    element = document.createElement('div');
    private onDataHandler: (data: string) => void = () => undefined;
    dispose = vi.fn();

    constructor(options: { theme?: unknown }) {
      this.options = options;
      const viewport = document.createElement('div');
      viewport.className = 'xterm-viewport';
      this.element.appendChild(viewport);
      mocks.terminals.push({
        emit: (value: string) => this.onDataHandler(value),
        writes: this.writes,
        options: this.options,
        viewport,
        dispose: this.dispose,
      });
    }

    loadAddon(): void {}
    open(host: HTMLElement): void {
      host.appendChild(this.element);
    }
    write(value: string): void {
      this.writes.push(value);
    }
    writeln(value: string): void {
      this.writes.push(value);
    }
    onData(callback: (data: string) => void): { dispose: ReturnType<typeof vi.fn> } {
      this.onDataHandler = callback;
      return { dispose: vi.fn() };
    }
  },
}));
vi.mock('@xterm/addon-fit', () => ({
  FitAddon: class {
    fit = vi.fn();
    constructor() {
      mocks.fits.push(this.fit);
    }
  },
}));
vi.mock('../../src/rpc/client', () => ({ rpc: mocks.rpc }));
vi.mock('../../src/desktop/theme', () => ({
  getActiveScheme: () => 'dark',
  subscribeScheme: (listener: (scheme: 'light' | 'dark') => void) => {
    mocks.schemeListener = listener;
    return () => {
      mocks.schemeListener = undefined;
    };
  },
  xtermTheme: (scheme: string) => ({
    scheme,
    background: scheme === 'dark' ? '#1e1e1e' : '#ffffff',
  }),
}));
vi.mock('../../src/i18n', () => ({ t: (text: string) => text }));
import { ShellTerminalPanel } from '../../src/panels/ShellTerminalPanel';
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
  mocks.rpc.mockImplementation((_method: string, params: { command: string; cwd: string }) =>
    Promise.resolve(
      params.command
        ? { output: `ran ${params.command}\n`, cwd: '/workspace', exitCode: 0 }
        : { output: '', cwd: '/workspace', exitCode: 0 }
    )
  );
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
describe('ShellTerminalPanel', () => {
  it('initializes the shell, runs commands, and follows theme changes', async () => {
    await act(async () => root.render(<ShellTerminalPanel />));
    await flush();

    const terminal = mocks.terminals[0]!;
    expect(mocks.rpc).toHaveBeenCalledWith('shell.run', { command: '', cwd: '' });
    expect(terminal.writes.join('')).toContain('System terminal');
    expect(terminal.writes.join('')).toContain('/workspace');

    act(() => {
      terminal.emit('echo hello');
      terminal.emit('\r');
    });
    await flush();
    expect(mocks.rpc).toHaveBeenCalledWith('shell.run', {
      command: 'echo hello',
      cwd: '/workspace',
    });
    expect(terminal.writes.join('')).toContain('ran echo hello');

    act(() => mocks.schemeListener?.('light'));
    expect(terminal.options.theme).toEqual({ scheme: 'light', background: '#ffffff' });
    expect(terminal.viewport.style.backgroundColor).toBe('rgb(255, 255, 255)');
    expect(mocks.fits[0]).toHaveBeenCalled();
  });
});
//=============================================================================
