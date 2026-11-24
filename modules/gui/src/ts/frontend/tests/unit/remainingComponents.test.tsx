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
  action: vi.fn(),
  assistantEnabled: true,
  busy: false,
  capabilities: { nflow: true, packageManager: true, packageUpdates: 2 },
  collapsed: false,
  closeMenu: vi.fn(),
  onPush: vi.fn(),
  openMenu: vi.fn(),
  permissionMode: 'always_ask',
  rpc: vi.fn(),
  runCell: vi.fn(),
  runWithMode: vi.fn(),
  subscribeToolEvents: vi.fn(),
  toggleCollapsed: vi.fn(),
  updateBlock: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/rpc/client', () => ({ onPush: mocks.onPush, rpc: mocks.rpc }));
vi.mock('../../src/notebook/kernel', () => ({ runCell: mocks.runCell }));
vi.mock('../../src/notebook/context', () => ({ useNotebook: () => ({ notebook: true }) }));
vi.mock('../../src/notebook/runMode', () => ({ runWithMode: mocks.runWithMode }));
vi.mock('../../src/components/DesktopIcon', () => ({ DesktopIcon: () => <span /> }));
vi.mock('../../src/components/CurrentDirectoryControl', () => ({
  CurrentDirectoryControl: () => <span>Directory</span>,
}));
vi.mock('../../src/desktop/actions', () => ({ executeDesktopAction: mocks.action }));
vi.mock('../../src/desktop/engineSession', () => ({
  isEngineBusy: () => mocks.busy,
  subscribeEngine: () => () => undefined,
}));
vi.mock('../../src/desktop/capabilities', () => ({
  getDesktopCapabilities: () => mocks.capabilities,
  packageUpdatesBadge: (updates: number) => (updates > 0 ? String(updates) : ''),
  subscribeDesktopCapabilities: () => () => undefined,
  useAssistantUiEnabled: () => mocks.assistantEnabled,
}));
vi.mock('../../src/desktop/platform', () => ({
  isWasmRuntime: () => false,
  primaryShortcut: (key: string) => `Ctrl+${key}`,
}));
vi.mock('../../src/desktop/menuKeyboard', () => ({ handleMenuKeyDown: vi.fn() }));
vi.mock('../../src/desktop/webTools', () => ({ subscribeToolEvents: mocks.subscribeToolEvents }));
vi.mock('../../src/desktop/assistantHistory', () => ({ loadAssistantHistory: vi.fn() }));
vi.mock('../../src/desktop/collapse', () => ({
  isGroupCollapsed: () => mocks.collapsed,
  onCollapseChange: () => () => undefined,
  toggleGroupCollapsed: mocks.toggleCollapsed,
}));
vi.mock('../../src/desktop/panelActions', () => ({ panelActionItems: () => [{ label: 'Close' }] }));
vi.mock('../../src/desktop/permissionMode', () => ({
  getPermissionMode: () => mocks.permissionMode,
  setPermissionMode: (mode: string) => {
    mocks.permissionMode = mode;
  },
  subscribePermissionMode: () => () => undefined,
}));
vi.mock('../../src/desktop/statusMessage', () => ({ useStatusMessage: () => 'Ready for input' }));
vi.mock('../../src/components/ContextMenu', () => ({
  ContextMenu: () => <span data-testid="context-menu" />,
  useContextMenu: () => ({ menu: null, openMenu: mocks.openMenu, closeMenu: mocks.closeMenu }),
}));
vi.mock('@nelson/assistant', () => ({
  AssistantPane: ({
    backend,
    codeActions,
  }: {
    backend: {
      interrupt: () => void;
      listModels: () => Promise<unknown>;
      loadHistory: () => Promise<unknown>;
      newConversation?: () => Promise<unknown>;
      runCode: (code: string) => void;
      sendPrompt: (prompt: string, model?: string) => Promise<unknown>;
      step: () => void;
      subscribe: (handler: () => void) => unknown;
    };
    codeActions: Array<{ label: string; run: (code: string) => void }>;
  }) => (
    <button
      onClick={() => {
        void backend.listModels();
        void backend.sendPrompt('What is x?', 'small');
        backend.subscribe(() => undefined);
        backend.interrupt();
        backend.runCode('x = 1');
        backend.step();
        void backend.loadHistory();
        void backend.newConversation?.();
        codeActions[0]?.run('y = 2');
      }}
    >
      Assistant pane
    </button>
  ),
}));
vi.mock('../../src/i18n', () => ({
  t: (text: string) => text,
  tf: (text: string, value: unknown) => text.replace('%1', String(value)),
}));
import { AssistantPermissionHost } from '../../src/components/AssistantPermissionHost';
import { DesktopToolbar } from '../../src/components/DesktopToolbar';
import { PermissionModeSelect } from '../../src/components/PermissionModeSelect';
import { ProgressDialogHost } from '../../src/components/ProgressDialogHost';
import { StatusBar } from '../../src/components/StatusBar';
import { ConsoleContextMenu, ConsoleFindBar } from '../../src/panels/ConsoleOverlays';
import { DiagnosticsPanel } from '../../src/panels/DiagnosticsPanel';
import { EditorAssistant } from '../../src/panels/EditorAssistant';
import { AssistantPanel } from '../../src/panels/AssistantPanel';
import { FigureMenuBar } from '../../src/panels/FigureMenuBar';
import { GroupCollapseAction } from '../../src/panels/GroupCollapseAction';
import { PanelHeaderActions } from '../../src/panels/PanelHeaderActions';
import { ControlConfig } from '../../src/notebook/blocks/ControlConfig';
import { LiveTaskCell } from '../../src/notebook/blocks/LiveTaskCell';
import { SliderCell } from '../../src/notebook/blocks/SliderCell';
import { NotebookAssistant } from '../../src/notebook/NotebookAssistant';
//=============================================================================
let host: HTMLDivElement;
let root: Root;
async function flush(): Promise<void> {
  for (let i = 0; i < 5; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
function change(
  element: HTMLInputElement | HTMLSelectElement,
  value: string,
  event = 'change'
): void {
  const prototype =
    element instanceof HTMLInputElement ? HTMLInputElement.prototype : HTMLSelectElement.prototype;
  Object.getOwnPropertyDescriptor(prototype, 'value')?.set?.call(element, value);
  act(() => element.dispatchEvent(new Event(event, { bubbles: true })));
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  mocks.assistantEnabled = true;
  mocks.busy = false;
  mocks.permissionMode = 'always_ask';
  mocks.collapsed = false;
  mocks.rpc.mockImplementation((method: string) => {
    if (method === 'workspace.list') return Promise.resolve({ variables: [{ name: 'series' }] });
    if (method === 'diagnostics.info')
      return Promise.resolve({
        backend: { name: 'Wasm', version: '1.0', launchMode: 'browser' },
        runtime: { name: 'Runtime', profile: 'Release', buildId: '42' },
        delivery: { files: 2, startupBytes: 1048576, onDemandBytes: 0, totalBytes: 1048576 },
        persistence: { commandHistory: true, preferencesPath: '/prefs', workspacePath: '/work' },
        capabilities: {
          features: { threadedWasm: true, nativeWasmExceptions: false },
          modules: ['core'],
          capabilities: ['plots'],
          unavailable: [],
        },
        browser: { platform: 'test', features: { webGl: true }, unsupported: [], notes: [] },
      });
    return Promise.resolve({ models: ['small'] });
  });
  mocks.runCell.mockResolvedValue({ output: 'done', figures: [{ image: 'data:image/png' }] });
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
describe('remaining notebook components', () => {
  it('runs live tasks, persists slider values, and configures controls', async () => {
    const liveBlock = { id: 'task', props: { op: 'mean', inputVar: 'series', outVar: 'result' } };
    const sliderBlock = {
      id: 'slider',
      props: { label: 'Level', varName: 'level', value: 1.25, min: 0, max: 2, step: 0.25 },
    };
    const editor = { updateBlock: mocks.updateBlock };
    await act(async () =>
      root.render(
        <>
          <LiveTaskCell block={liveBlock} editor={editor} />
          <SliderCell block={sliderBlock} editor={editor} />
          <ControlConfig block={{ props: {} }} editor={editor} slider dropdown />
        </>
      )
    );
    await flush();

    expect(host.textContent).toContain('result = mean(series)');
    const taskSelect = host.querySelectorAll('select')[0]!;
    change(taskSelect, 'plot');
    await flush();
    expect(mocks.runCell).toHaveBeenCalledWith('plot(series)');
    expect(mocks.updateBlock).toHaveBeenCalledWith(
      liveBlock,
      expect.objectContaining({ props: expect.objectContaining({ output: 'done' }) })
    );

    const slider = host.querySelector<HTMLInputElement>('input[type="range"]')!;
    change(slider, '1.5', 'input');
    act(() => slider.dispatchEvent(new Event('pointerup', { bubbles: true })));
    expect(mocks.updateBlock).toHaveBeenCalledWith(sliderBlock, { props: { value: 1.5 } });
    expect(mocks.runWithMode).toHaveBeenCalledWith(expect.anything(), 'all', 'slider');

    const configSelects = host.querySelectorAll<HTMLSelectElement>('.nls-cfg select');
    change(configSelects[0]!, 'reactive');
    change(configSelects[1]!, 'release');
    expect(mocks.updateBlock).toHaveBeenCalledWith(expect.anything(), {
      props: { runOn: 'release' },
    });
  });
});
//=============================================================================
describe('desktop controls and overlays', () => {
  it('routes toolbar, permission and panel actions', async () => {
    await act(async () =>
      root.render(
        <>
          <DesktopToolbar />
          <PermissionModeSelect />
          <StatusBar />
          <PanelHeaderActions activePanel={{ id: 'files' }} containerApi={{}} />
        </>
      )
    );
    expect(host.textContent).toContain('Ready for input');
    act(() => host.querySelector<HTMLButtonElement>('[aria-label="NFlow"]')!.click());
    act(() => host.querySelector<HTMLButtonElement>('[aria-label^="Package Manager"]')!.click());
    act(() => host.querySelector<HTMLButtonElement>('[aria-label="Text Editor"]')!.click());
    act(() => host.querySelector<HTMLButtonElement>('[aria-label="New Notebook"]')!.click());
    act(() =>
      host.querySelector<HTMLButtonElement>('[aria-label="Execute a Nelson file"]')!.click()
    );
    act(() => host.querySelector<HTMLButtonElement>('[aria-label="More actions"]')!.click());
    act(() => host.querySelector<HTMLButtonElement>('[role="menuitem"]')!.click());
    const mode = host.querySelector<HTMLSelectElement>('.assistant-mode-bar__select')!;
    change(mode, 'full');
    act(() => host.querySelector<HTMLButtonElement>('[aria-label="Panel actions"]')!.click());
    expect(mocks.action).toHaveBeenCalledWith('window.nflow');
    expect(mocks.action).toHaveBeenCalledWith('tools.packageManager');
    expect(mocks.action).toHaveBeenCalledWith('file.editor');
    expect(mocks.action).toHaveBeenCalledWith('file.newNotebook');
    expect(mocks.action).toHaveBeenCalledWith('file.execute');
    expect(mocks.action).toHaveBeenCalledWith('file.loadWorkspace');
    expect(mocks.openMenu).toHaveBeenCalledOnce();
    expect(mocks.permissionMode).toBe('full');

    mocks.busy = true;
    await act(async () => root.render(<DesktopToolbar />));
    expect(
      host.querySelector<HTMLButtonElement>('[aria-label="Execute a Nelson file"]')!.disabled
    ).toBe(true);
    act(() =>
      host.querySelector<HTMLButtonElement>('[aria-label="Stop the current execution"]')!.click()
    );
    expect(mocks.action).toHaveBeenCalledWith('engine.stop');
  });

  it('shows and answers an assistant permission request', async () => {
    let eventHandler: ((channel: string, raw: string) => void) | undefined;
    mocks.subscribeToolEvents.mockImplementation(
      (_name: string, handler: (channel: string, raw: string) => void) => {
        eventHandler = handler;
        return () => undefined;
      }
    );
    await act(async () => root.render(<AssistantPermissionHost />));
    act(() => eventHandler?.('permission', JSON.stringify({ id: 9, tool: 'read', path: '/a.m' })));
    expect(host.textContent).toContain('Assistant permission');
    act(() => host.querySelector<HTMLButtonElement>('.dialog-btn--default')!.click());
    expect(mocks.rpc).toHaveBeenCalledWith('assistant.permissionReply', {
      id: 9,
      decision: 'allow_once',
    });
  });

  it('provides find and context menu actions in the console', async () => {
    const callbacks = {
      clear: vi.fn(),
      close: vi.fn(),
      copy: vi.fn(),
      exportHtml: vi.fn(),
      find: vi.fn(),
      help: vi.fn(),
      paste: vi.fn(),
      print: vi.fn(),
      selectAll: vi.fn(),
      step: vi.fn(),
      term: vi.fn(),
      toggle: vi.fn(),
    };
    const ref = { current: null };
    await act(async () =>
      root.render(
        <>
          <ConsoleFindBar
            find={{ term: 'abc', index: 0 }}
            findRef={ref}
            matchCount={2}
            onClose={callbacks.close}
            onStep={callbacks.step}
            onTermChange={callbacks.term}
          />
          <ConsoleContextMenu
            menu={{ x: 3, y: 4, hasSelection: true }}
            onClear={callbacks.clear}
            onCopy={callbacks.copy}
            onExportHtml={callbacks.exportHtml}
            onFind={callbacks.find}
            onHelp={callbacks.help}
            onPaste={callbacks.paste}
            onPrint={callbacks.print}
            onSelectAll={callbacks.selectAll}
            onToggleWrap={callbacks.toggle}
            wrap
          />
        </>
      )
    );
    const input = host.querySelector<HTMLInputElement>('.console-find-bar__input')!;
    change(input, 'next');
    act(() => input.dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true })));
    act(() =>
      host
        .querySelectorAll<HTMLElement>('.console-menu__item')[1]!
        .dispatchEvent(new MouseEvent('mousedown', { bubbles: true }))
    );
    expect(callbacks.term).toHaveBeenCalledWith('next');
    expect(callbacks.step).toHaveBeenCalledWith(1);
    expect(callbacks.copy).toHaveBeenCalledOnce();
  });
});
//=============================================================================
describe('desktop panels', () => {
  it('renders runtime diagnostics and refreshes the data', async () => {
    await act(async () => root.render(<DiagnosticsPanel />));
    await flush();
    expect(host.textContent).toContain('Runtime diagnostics');
    expect(host.textContent).toContain('1.00 MiB');
    act(() => host.querySelector<HTMLButtonElement>('button')!.click());
    await flush();
    expect(mocks.rpc).toHaveBeenCalledWith('diagnostics.info');
  });

  it('opens figure menus and routes a selected handle', async () => {
    const select = vi.fn();
    await act(async () =>
      root.render(
        <FigureMenuBar
          menus={[
            { handle: 1, text: 'File', children: [{ handle: 2, text: 'Save' }] },
            { handle: 3, text: 'Help' },
          ]}
          onSelect={select}
        />
      )
    );
    const fileMenu = host.querySelector<HTMLElement>('.figure-menubar > div > div')!;
    expect(fileMenu.textContent).toBe('File');
    act(() => fileMenu.dispatchEvent(new MouseEvent('click', { bubbles: true })));
    await flush();
    expect(host.innerHTML).toContain('Save');
    act(() => host.querySelector<HTMLElement>('.figure-menu-item > div')!.click());
    act(() =>
      host.querySelector<HTMLElement>('.figure-menubar > div:nth-of-type(2) > div')!.click()
    );
    expect(select).toHaveBeenCalledWith(2);
    expect(select).toHaveBeenCalledWith(3);
  });

  it('renders assistant wrappers and their code actions', async () => {
    const insert = vi.fn();
    const addCell = vi.fn();
    await act(async () =>
      root.render(
        <>
          <EditorAssistant targetLabel="editor" onInsert={insert} />
          <NotebookAssistant targetLabel="notebook" onAddCell={addCell} />
          <AssistantPanel />
        </>
      )
    );
    const panes = host.querySelectorAll('button');
    act(() => panes.forEach((pane) => pane.click()));
    expect(insert).toHaveBeenCalledWith('x = 1');
    expect(addCell).toHaveBeenCalledWith('x = 1', true);
    expect(mocks.rpc).toHaveBeenCalledWith('term.input', { line: 'x = 1' });
    expect(mocks.rpc).toHaveBeenCalledWith('assistant.prompt', {
      prompt: 'What is x?',
      model: 'small',
    });
    expect(mocks.rpc).toHaveBeenCalledWith('assistant.step', {});
  });

  it('hides optional notebook and editor assistants when the capability is disabled', async () => {
    mocks.assistantEnabled = false;
    await act(async () =>
      root.render(
        <>
          <EditorAssistant targetLabel="editor" onInsert={vi.fn()} />
          <NotebookAssistant targetLabel="notebook" onAddCell={vi.fn()} />
        </>
      )
    );
    expect(host.innerHTML).toBe('');
  });

  it('toggles dock groups and ignores floating groups', async () => {
    const group = { api: { location: { type: 'panel' } } };
    await act(async () => root.render(<GroupCollapseAction group={group} />));
    act(() => host.querySelector<HTMLButtonElement>('button')!.click());
    expect(mocks.toggleCollapsed).toHaveBeenCalledWith(group);
    await act(async () =>
      root.render(<GroupCollapseAction group={{ api: { location: { type: 'floating' } } }} />)
    );
    expect(host.querySelector('button')).toBeNull();
  });
});
//=============================================================================
describe('progress dialogs', () => {
  it('displays determinate and indeterminate progress pushed by the engine', async () => {
    let push: ((payload: Record<string, unknown>) => void) | undefined;
    mocks.onPush.mockImplementation(
      (_name: string, handler: (payload: Record<string, unknown>) => void) => {
        push = handler;
        return () => undefined;
      }
    );
    await act(async () => root.render(<ProgressDialogHost />));
    act(() => push?.({ id: 1, visible: true, title: 'Saving', value: 5, minimum: 0, maximum: 10 }));
    expect(host.textContent).toContain('50%');
    act(() => push?.({ id: 2, visible: true, title: 'Waiting', value: 0, minimum: 1, maximum: 1 }));
    expect(host.querySelectorAll('[role="progressbar"]')).toHaveLength(1);
    act(() => push?.({ id: 1, visible: false }));
    expect(host.textContent).not.toContain('Saving');
  });
});
//=============================================================================
