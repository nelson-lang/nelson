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
const mocks = vi.hoisted(() => {
  const actionRun = vi.fn();
  const model = {
    uri: { toString: () => 'file:///work/demo.m' },
    getAlternativeVersionId: vi.fn(() => 1),
    getLineContent: vi.fn((line: number) => (line === 1 ? '%% Demo' : 'x = 1')),
    getLinesContent: vi.fn(() => ['%% Demo', 'x = 1']),
    getLineCount: vi.fn(() => 2),
    getLineMaxColumn: vi.fn(() => 6),
    getValue: vi.fn(() => '%% Demo\nx = 1'),
    getValueLength: vi.fn(() => 13),
    getValueInRange: vi.fn(() => 'x = 1'),
    getFullModelRange: vi.fn(() => ({})),
    getWordAtPosition: vi.fn(() => ({ word: 'plot' })),
    getDecorationRange: vi.fn(() => null),
    pushEditOperations: vi.fn(),
  };
  const dom = document.createElement('div');
  const editor = {
    getModel: vi.fn(() => model),
    getValue: vi.fn(() => model.getValue()),
    getSelection: vi.fn(() => ({
      isEmpty: () => true,
      positionLineNumber: 2,
      getPosition: () => ({ lineNumber: 2, column: 1 }),
    })),
    getPosition: vi.fn(() => ({ lineNumber: 2, column: 1 })),
    getAction: vi.fn(() => ({ run: actionRun })),
    deltaDecorations: vi.fn(() => []),
    onDidFocusEditorText: vi.fn(),
    onMouseDown: vi.fn(),
    getDomNode: vi.fn(() => dom),
    getTargetAtClientPoint: vi.fn(() => null),
    addCommand: vi.fn(),
    addAction: vi.fn(),
    updateOptions: vi.fn(),
    executeEdits: vi.fn(),
    revealLine: vi.fn(),
    revealLineInCenter: vi.fn(),
    setPosition: vi.fn(),
    focus: vi.fn(),
  };
  const monaco = {
    KeyMod: { CtrlCmd: 1, Shift: 2 },
    KeyCode: { KeyS: 1, F9: 2, Enter: 3, F5: 4, F12: 5, F10: 6, F11: 7, F6: 8, KeyO: 9 },
    MarkerSeverity: { Error: 1, Warning: 2, Info: 3 },
    editor: {
      MouseTargetType: { GUTTER_GLYPH_MARGIN: 1, GUTTER_LINE_NUMBERS: 2 },
      setModelMarkers: vi.fn(),
    },
    languages: {
      SymbolKind: { Function: 1, Namespace: 2 },
      CompletionItemKind: { Variable: 1, Function: 2, Method: 3, File: 4 },
      getLanguages: vi.fn(() => []),
      register: vi.fn(),
      setLanguageConfiguration: vi.fn(),
      registerHoverProvider: vi.fn(),
      registerSignatureHelpProvider: vi.fn(),
      registerDocumentSymbolProvider: vi.fn(),
      registerCodeActionProvider: vi.fn(),
      registerCompletionItemProvider: vi.fn(),
    },
  };
  return {
    model,
    editor,
    monaco,
    mounted: false,
    ribbonActions: [] as Array<{ key: string; title?: string; onClick: () => void }>,
    rpc: vi.fn(),
    actionRun,
    ensurePanel: vi.fn(),
    runCommand: vi.fn(),
    openEditor: vi.fn(),
    pushHandlers: new Map<string, (payload: unknown) => void>(),
    requestSavePath: vi.fn(),
    externalChangeAction: vi.fn(),
    assistantEnabled: false,
    wasm: true,
  };
});
//=============================================================================
vi.mock('@monaco-editor/react', () => ({
  default: ({
    onMount,
    onChange,
  }: {
    onMount: (editor: unknown, monaco: unknown) => void;
    onChange: () => void;
  }) => {
    if (!mocks.mounted) {
      mocks.mounted = true;
      queueMicrotask(() => onMount(mocks.editor, mocks.monaco));
    }
    return (
      <button data-testid="monaco-editor" onClick={onChange}>
        Editor
      </button>
    );
  },
}));
vi.mock('../../src/rpc/client', () => ({
  onPush: (name: string, handler: (payload: unknown) => void) => {
    mocks.pushHandlers.set(name, handler);
    return () => mocks.pushHandlers.delete(name);
  },
  rpc: mocks.rpc,
}));
vi.mock('../../src/components/DesktopFilePickerHost', () => ({
  requestSavePath: mocks.requestSavePath,
}));
vi.mock('../../src/desktop/paths', () => ({
  baseName: (path: string) => path.split(/[\\/]/).pop() ?? path,
  dirName: (path: string) => path.replace(/[\\/][^\\/]+$/, ''),
}));
vi.mock('../../src/desktop/engineSession', () => ({
  isEngineBusy: () => false,
  onEngineReady: vi.fn(() => () => undefined),
  runCommand: mocks.runCommand,
  subscribeEngine: vi.fn(() => () => undefined),
}));
vi.mock('../../src/desktop/desktop', () => ({
  openHelp: vi.fn(),
  openEditor: mocks.openEditor,
  ensureCorePanel: mocks.ensurePanel,
}));
vi.mock('../../src/desktop/webTools', () => ({
  subscribeToolEvents: vi.fn(() => () => undefined),
}));
vi.mock('../../src/desktop/editorInsertRouter', () => ({ takePendingFileInsertFor: () => null }));
vi.mock('../../src/panels/EditorRibbon', () => ({
  EditorRibbon: ({
    groups,
  }: {
    groups: Array<{
      actions: Array<{ key: string; title?: string; label: React.ReactNode; onClick: () => void }>;
    }>;
  }) => (
    <div
      data-testid="editor-ribbon"
      ref={() => {
        mocks.ribbonActions = groups.flatMap((group) => group.actions);
      }}
    >
      {groups
        .flatMap((group) => group.actions)
        .map((action) => (
          <button key={action.key} title={action.title} onClick={action.onClick}>
            {action.label}
          </button>
        ))}
    </div>
  ),
}));
vi.mock('../../src/desktop/theme', () => ({
  getActiveScheme: () => 'light',
  subscribeScheme: vi.fn(() => () => undefined),
}));
vi.mock('../../src/desktop/prefs', () => ({
  getPrefs: () => ({ editorFontSize: 13, editorTabSize: 2 }),
  subscribePrefs: vi.fn(() => () => undefined),
}));
vi.mock('../../src/components/DesktopIcon', () => ({ DesktopIcon: () => <span /> }));
vi.mock('../../src/panels/EditorAssistant', () => ({ EditorAssistant: () => <aside /> }));
vi.mock('../../src/desktop/platform', () => ({ isWasmRuntime: () => mocks.wasm }));
vi.mock('../../src/desktop/capabilities', () => ({
  useAssistantUiEnabled: () => mocks.assistantEnabled,
}));
vi.mock('../../src/components/BreakpointPopover', () => ({ BreakpointPopover: () => <div /> }));
vi.mock('../../src/editor/monacoSetup', () => ({ setupMonaco: vi.fn() }));
vi.mock('../../src/editor/debugDecorations', () => ({
  breakpointDecoration: vi.fn(() => ({})),
  breakpointMarkerState: vi.fn(() => 'enabled'),
  breakpointMoves: () => [],
  dataTipExpression: vi.fn(() => ''),
  debugLineDecorations: () => [],
  pendingBreakpoints: () => [],
  samePath: (left: string, right: string) => left === right,
}));
vi.mock('../../src/i18n', () => ({
  t: (text: string) => text,
  tf: (text: string, ...values: unknown[]) =>
    values.reduce((current, value, index) => current.replace(`%${index + 1}`, String(value)), text),
  subscribeTranslations: vi.fn(() => () => undefined),
}));
vi.mock('../../src/editor/externalChange', () => ({
  externalChangeAction: mocks.externalChangeAction,
  rpcFailureReason: () => '',
}));
import { EditorPanel } from '../../src/panels/EditorPanel';
//=============================================================================
let root: Root;
let host: HTMLDivElement;
async function flush(): Promise<void> {
  for (let i = 0; i < 10; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
function ribbonAction(key: string): { onClick: () => void } {
  const action = mocks.ribbonActions.find((item) => item.key === key);
  expect(action).toBeTruthy();
  return action!;
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  mocks.mounted = false;
  mocks.pushHandlers.clear();
  mocks.assistantEnabled = false;
  mocks.wasm = true;
  mocks.requestSavePath.mockResolvedValue('C:/work/saved.m');
  mocks.externalChangeAction.mockReturnValue('forget');
  mocks.actionRun.mockClear();
  mocks.rpc.mockImplementation((method: string) => {
    if (method === 'editor.open')
      return Promise.resolve({
        content: '%% Demo\nx = 1',
        language: 'nelson',
        stamp: { modified: 1 },
      });
    if (method === 'editor.save') return Promise.resolve({ stamp: { modified: 2 } });
    if (method === 'editor.stat') return Promise.resolve({ modified: 2 });
    if (method === 'debugger.state')
      return Promise.resolve({
        running: false,
        paused: false,
        stack: [],
        revision: 1,
        breakpointsRevision: 1,
      });
    if (method === 'debugger.getBreakpoints')
      return Promise.resolve({ breakpoints: [], lines: [] });
    if (method === 'debugger.listBreakpoints')
      return Promise.resolve({ errorBreakpoints: { error: false, caughtError: false } });
    if (method === 'code.analyze')
      return Promise.resolve({
        diagnostics: [
          {
            severity: 'warning',
            message: 'Style',
            ruleName: 'style',
            lineStart: 2,
            lineEnd: 2,
            columnStart: 1,
            columnEnd: 2,
          },
        ],
      });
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
describe('EditorPanel', () => {
  it('opens a source file, mounts Monaco, and routes editor actions', async () => {
    await act(async () => root.render(<EditorPanel path="C:/work/demo.m" line={2} />));
    await flush();

    expect(host.querySelector('[data-testid="monaco-editor"]')).toBeTruthy();
    expect(mocks.rpc).toHaveBeenCalledWith('editor.open', { path: 'C:/work/demo.m' });
    expect(mocks.monaco.languages.register).toHaveBeenCalledWith({
      id: 'nelson',
      extensions: ['.m'],
    });
    expect(mocks.editor.revealLineInCenter).toHaveBeenCalledWith(2);

    act(() => ribbonAction('eval').onClick());
    expect(mocks.runCommand).toHaveBeenCalledWith('x = 1');
    act(() => ribbonAction('wrap').onClick());
    expect(mocks.editor.updateOptions).toHaveBeenCalledWith({ wordWrap: 'on' });
  });

  it('routes file, navigation, section, analysis and breakpoint ribbon commands', async () => {
    await act(async () => root.render(<EditorPanel path="C:/work/demo.m" />));
    await flush();

    act(() => ribbonAction('new').onClick());
    act(() => ribbonAction('find').onClick());
    act(() => ribbonAction('goto').onClick());
    act(() => ribbonAction('sym').onClick());
    act(() => ribbonAction('comment').onClick());
    act(() => ribbonAction('format').onClick());
    act(() => ribbonAction('break').onClick());
    act(() => ribbonAction('runsec').onClick());
    act(() => ribbonAction('issues').onClick());
    act(() => ribbonAction('prof').onClick());
    act(() => ribbonAction('bp').onClick());
    act(() => ribbonAction('clearbp').onClick());
    act(() => ribbonAction('pauseerr').onClick());
    act(() => ribbonAction('pausecaught').onClick());
    await flush();

    expect(mocks.openEditor).toHaveBeenCalledWith('untitled.m');
    expect(mocks.actionRun).toHaveBeenCalledTimes(5);
    expect(mocks.editor.executeEdits).toHaveBeenCalledWith('nelson-section', expect.any(Array));
    expect(mocks.runCommand).toHaveBeenCalledWith('x = 1');
    expect(mocks.ensurePanel).toHaveBeenCalledWith('profiler');
    expect(mocks.rpc).toHaveBeenCalledWith('debugger.toggleBreakpoint', {
      file: 'C:/work/demo.m',
      line: 2,
    });
    expect(mocks.rpc).toHaveBeenCalledWith('debugger.removeAllBreakpoints', {});
    expect(mocks.rpc).toHaveBeenCalledWith('debugger.setErrorBreakpoints', {
      error: true,
      caughtError: false,
    });
  });

  it('supports assistant, debugger, Save As and an external file-change prompt', async () => {
    mocks.wasm = false;
    mocks.assistantEnabled = true;
    mocks.externalChangeAction.mockReturnValue('ask');
    await act(async () => root.render(<EditorPanel path="C:/work/demo.m" />));
    await flush();

    act(() => ribbonAction('assistant').onClick());
    await act(async () => {
      ribbonAction('saveas').onClick();
      await Promise.resolve();
    });
    await flush();
    expect(host.querySelector('aside')).toBeTruthy();
    expect(mocks.rpc).toHaveBeenCalledWith('editor.save', {
      path: 'C:/work/saved.m',
      content: '%% Demo\nx = 1',
    });
    expect(mocks.openEditor).toHaveBeenCalledWith('C:/work/saved.m');

    act(() => window.dispatchEvent(new Event('focus')));
    await flush();
    expect(host.textContent).toContain('Do you want to reopen it?');
    act(() =>
      mocks.pushHandlers.get('debugger.state')?.({
        canStep: true,
        currentFile: 'C:/work/demo.m',
        currentLine: 2,
        function: 'demo',
        paused: true,
        revision: 7,
        running: true,
      })
    );
    act(() => ribbonAction('issues').onClick());
    await flush();
    expect(host.querySelector('.editor-debugbar')).toBeTruthy();
    act(() => ribbonAction('step').onClick());
    act(() => ribbonAction('run').onClick());
    await flush();
    expect(mocks.rpc).toHaveBeenCalledWith('debugger.command', { cmd: 'step' });
    expect(mocks.rpc).toHaveBeenCalledWith('debugger.command', { cmd: 'continue' });
  });
});
//=============================================================================
