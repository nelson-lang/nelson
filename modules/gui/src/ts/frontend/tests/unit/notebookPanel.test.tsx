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
interface TestBlock {
  id?: string;
  type: string;
  props?: Record<string, unknown>;
  content?: unknown[];
}
//=============================================================================
const mocks = vi.hoisted(() => {
  const state: { blocks: TestBlock[] } = { blocks: [] };
  const editor = {
    get document() {
      return state.blocks;
    },
    getBlock: vi.fn((id: string) => state.blocks.find((block) => block.id === id)),
    getTextCursorPosition: vi.fn(() => ({ block: state.blocks[state.blocks.length - 1] })),
    replaceBlocks: vi.fn((_previous: TestBlock[], next: TestBlock[]) => {
      state.blocks = next;
    }),
    insertBlocks: vi.fn((next: TestBlock[]) => {
      const inserted = next.map((block, index) => ({ ...block, id: `inserted-${index}` }));
      state.blocks.push(...inserted);
      return inserted;
    }),
    updateBlock: vi.fn((block: TestBlock, update: Partial<TestBlock>) => {
      Object.assign(block, update, { props: { ...block.props, ...update.props } });
    }),
  };
  return {
    state,
    editor,
    runCell: vi.fn(),
    resetWorkspace: vi.fn(),
    applyWorkspace: vi.fn(),
    closeLiveFigures: vi.fn(),
    emitLocalPushValue: vi.fn(),
    rpc: vi.fn(),
    notebookCommand: undefined as undefined | ((command: string) => void),
    saveNotebookDocument: vi.fn(),
    toolHandler: undefined as undefined | ((channel: string, text: string) => void),
    useAssistant: false,
    wasm: true,
  };
});
//=============================================================================
vi.mock('@blocknote/mantine', () => ({
  BlockNoteView: ({ children }: { children?: React.ReactNode }) => (
    <div data-testid="document">{children}</div>
  ),
}));
vi.mock('@blocknote/react', () => ({
  useCreateBlockNote: () => mocks.editor,
  SuggestionMenuController: () => null,
  getDefaultReactSlashMenuItems: () => [],
}));
vi.mock('@blocknote/core', () => ({ filterSuggestionItems: (items: unknown[]) => items }));
vi.mock('../../src/notebook/schema', () => ({
  schema: {},
  CONTROL_TYPES: ['slider', 'runbutton'],
  defaultBlockFor: (type: string) => ({
    type,
    props: { code: type === 'codecell' ? 'y = 2 + 2' : '' },
  }),
}));
vi.mock('../../src/notebook/initialContent', () => ({
  initialContent: () => [
    { id: 'heading-1', type: 'heading', props: { level: 1 }, content: [{ text: 'Example' }] },
    { id: 'code-1', type: 'codecell', props: { code: 'x = 1', figures: '[]' } },
  ],
}));
vi.mock('../../src/notebook/kernel', () => ({
  runCell: mocks.runCell,
  resetWorkspace: mocks.resetWorkspace,
  applyWorkspace: mocks.applyWorkspace,
}));
vi.mock('../../src/rpc/client', () => ({
  emitLocalPushValue: mocks.emitLocalPushValue,
  rpc: mocks.rpc,
}));
vi.mock('../../src/notebook/runMode', () => ({
  controlAssignment: (block: { props?: { varName?: string } }) => block.props?.varName ?? '',
  isAliasControl: () => false,
  pendingAliases: () => [],
}));
vi.mock('../../src/notebook/reactive', () => ({
  computeStale: () => new Set<string>(),
  reactiveTargets: () => new Set<string>(),
}));
vi.mock('../../src/notebook/liveFigures', () => ({
  closeLiveFigures: mocks.closeLiveFigures,
  markFiguresLive: vi.fn(),
  onLiveFigureClosed: () => () => undefined,
  parseFigureHandles: () => [],
}));
vi.mock('../../src/notebook/cellOutputs', () => ({ errorCellIds: () => [] }));
vi.mock('../../src/components/DesktopIcon', () => ({ DesktopIcon: () => <span /> }));
vi.mock('../../src/desktop/webTools', () => ({
  subscribeToolEvents: (_name: string, handler: (channel: string, text: string) => void) => {
    mocks.toolHandler = handler;
    return () => {
      mocks.toolHandler = undefined;
    };
  },
}));
vi.mock('../../src/notebook/NotebookAssistant', () => ({
  NotebookAssistant: ({ onAddCell }: { onAddCell: (code: string, run: boolean) => void }) => (
    <button onClick={() => onAddCell('answer = 42', true)}>Assistant add</button>
  ),
}));
vi.mock('../../src/notebook/exporters', () => ({
  blocksToDocx: vi.fn(),
  blocksToHtml: () => '<p>document</p>',
  blocksToIpynb: () => '{}',
  blocksToM: () => 'x = 1',
  blocksToMarkdown: () => '# document',
  inlineText: (block: { content?: { text?: string }[] }) => block.content?.[0]?.text ?? '',
  ipynbToBlocks: vi.fn(),
  isMarkedLiveM: vi.fn(),
  mScriptToBlocks: vi.fn(),
  mToBlocks: vi.fn(),
}));
vi.mock('../../src/notebook/nlxFormat', () => ({
  base64ToBytes: vi.fn(),
  parseNlx: vi.fn(),
  serializeNlx: () => new Uint8Array(),
}));
vi.mock('../../src/notebook/commands', () => ({
  onNotebookCommand: (isActive: () => boolean, handler: (command: string) => void) => {
    mocks.notebookCommand = (command) => {
      if (isActive()) handler(command);
    };
    return () => {
      mocks.notebookCommand = undefined;
    };
  },
}));
vi.mock('../../src/components/useMenuDismiss', () => ({ useMenuDismiss: vi.fn() }));
vi.mock('../../src/components/DesktopFilePickerHost', () => ({ requestSavePath: vi.fn() }));
vi.mock('../../src/desktop/platform', () => ({ isWasmRuntime: () => mocks.wasm }));
vi.mock('../../src/desktop/capabilities', () => ({
  useAssistantUiEnabled: () => mocks.useAssistant,
}));
vi.mock('../../src/notebook/saveDocument', () => ({
  hasFormat: (path: string | undefined, format: string) => path?.endsWith(`.${format}`) ?? false,
  saveNotebookDocument: mocks.saveNotebookDocument,
}));
vi.mock('../../src/desktop/paths', () => ({
  baseName: (path: string) => path.split('/').pop() ?? path,
}));
vi.mock('../../src/i18n', () => ({ t: (text: string) => text, tf: (text: string) => text }));
import { NotebookPanel } from '../../src/notebook/NotebookPanel';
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
function clickButton(label: string): void {
  const button = Array.from(host.querySelectorAll('button')).find(
    (item) => item.textContent?.trim() === label
  );
  expect(button).toBeTruthy();
  act(() => button!.dispatchEvent(new MouseEvent('click', { bubbles: true })));
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  mocks.state.blocks = [];
  mocks.runCell.mockResolvedValue({ ok: true, output: 'done', figures: [], errorMessage: '' });
  mocks.resetWorkspace.mockResolvedValue({ ok: true });
  mocks.applyWorkspace.mockResolvedValue(undefined);
  mocks.rpc.mockResolvedValue({});
  mocks.notebookCommand = undefined;
  mocks.toolHandler = undefined;
  mocks.useAssistant = false;
  mocks.wasm = true;
  mocks.saveNotebookDocument.mockResolvedValue({ kind: 'saved', path: '/work/saved.nlx' });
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
describe('NotebookPanel', () => {
  it('initializes an untitled document, runs its code, and refreshes desktop listeners', async () => {
    await act(async () => root.render(<NotebookPanel />));
    await flush();

    expect(mocks.editor.replaceBlocks).toHaveBeenCalledOnce();
    expect(mocks.resetWorkspace).toHaveBeenCalledOnce();
    expect(mocks.runCell).toHaveBeenCalledWith('x = 1', [], { resetLiveFigures: false });
    expect(mocks.emitLocalPushValue).toHaveBeenCalledWith('workspace.changed', {});
    expect(host.querySelector('[data-testid="document"]')).toBeTruthy();
  });

  it('inserts a code cell and clears the output of executed cells from the toolbar', async () => {
    await act(async () => root.render(<NotebookPanel />));
    await flush();

    const insertMenu = Array.from(host.querySelectorAll('summary')).find((item) =>
      item.textContent?.includes('Insert')
    );
    act(() =>
      insertMenu!.dispatchEvent(new MouseEvent('click', { bubbles: true, cancelable: true }))
    );
    clickButton('Code cell');
    expect(mocks.editor.insertBlocks).toHaveBeenCalledWith(
      [{ type: 'codecell', props: { code: 'y = 2 + 2' } }],
      expect.anything(),
      'after'
    );

    clickButton('Clear');
    expect(mocks.editor.updateBlock).toHaveBeenCalledWith(
      expect.objectContaining({ id: 'code-1' }),
      expect.objectContaining({ props: expect.objectContaining({ output: '', figures: '[]' }) })
    );
  });

  it('toggles document views and exports the current notebook formats', async () => {
    const anchorClick = vi
      .spyOn(HTMLAnchorElement.prototype, 'click')
      .mockImplementation(() => undefined);
    vi.stubGlobal('URL', {
      ...URL,
      createObjectURL: vi.fn(() => 'blob:test'),
      revokeObjectURL: vi.fn(),
    });
    await act(async () => root.render(<NotebookPanel />));
    await flush();

    clickButton('Output below');
    clickButton('Outline');
    clickButton('Hide code');
    expect(host.querySelector('.nls-outline')).toBeTruthy();
    expect(host.querySelector('[aria-pressed="true"]')).toBeTruthy();

    const exportMenu = Array.from(host.querySelectorAll('summary')).find((item) =>
      item.textContent?.includes('Export')
    )!;
    act(() =>
      exportMenu.dispatchEvent(new MouseEvent('click', { bubbles: true, cancelable: true }))
    );
    await flush();
    clickButton('HTML…');
    expect(anchorClick).toHaveBeenCalledOnce();
  });

  it('handles menu-bar saves and routes generated assistant cells in a desktop notebook', async () => {
    mocks.wasm = false;
    mocks.useAssistant = true;
    const panelApi = { isActive: true, setTitle: vi.fn() };
    await act(async () => root.render(<NotebookPanel panelApi={panelApi} path="/work/demo.nlx" />));
    await flush();

    act(() => mocks.notebookCommand?.('save'));
    await flush();
    expect(mocks.saveNotebookDocument).toHaveBeenCalledWith(
      expect.objectContaining({ format: 'nlx', path: '/work/demo.nlx', saveAs: false }),
      expect.anything()
    );
    expect(panelApi.setTitle).toHaveBeenCalledWith('saved');
    expect(host.textContent).toContain('Saved %1');

    clickButton('Assistant');
    clickButton('Assistant add');
    await flush();
    expect(mocks.editor.insertBlocks).toHaveBeenCalledWith(
      [{ type: 'codecell', props: { code: 'answer = 42' } }],
      undefined,
      'after'
    );
    expect(mocks.runCell).toHaveBeenCalledWith('answer = 42', [], { resetLiveFigures: true });

    act(() => mocks.toolHandler?.('notebookInsert', JSON.stringify({ text: 'z = 3', run: false })));
    expect(mocks.editor.insertBlocks).toHaveBeenCalledWith(
      [{ type: 'codecell', props: { code: 'z = 3' } }],
      expect.anything(),
      'after'
    );
  });

  it('reports save failures and ignores commands for an inactive notebook tab', async () => {
    mocks.saveNotebookDocument.mockResolvedValue({ kind: 'error', message: 'disk full' });
    const panelApi = { isActive: false, setTitle: vi.fn() };
    await act(async () => root.render(<NotebookPanel panelApi={panelApi} path="/work/demo.nlx" />));
    await flush();
    act(() => mocks.notebookCommand?.('save'));
    await flush();
    expect(mocks.saveNotebookDocument).not.toHaveBeenCalled();

    await act(async () => root.render(<NotebookPanel path="/work/demo.nlx" />));
    await flush();
    act(() => mocks.notebookCommand?.('saveAs'));
    await flush();
    expect(host.textContent).toContain('Save failed: %1');
  });
});
//=============================================================================
