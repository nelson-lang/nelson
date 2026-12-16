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
  serializeDiagram: vi.fn(),
  toJSON: vi.fn(),
  parseDiagram: vi.fn(),
  sanitizeFilename: vi.fn(),
  loadDiagram: vi.fn(),
  clearDocumentDiagnostics: vi.fn(),
  nflowRpc: vi.fn(),
  chooseDirectoryViaDialog: vi.fn(),
  renderBlockLibrary: vi.fn(),
  setStatus: vi.fn(),
  buildCodegenDiagramPayload: vi.fn(),
  buildSubsystemSpec: vi.fn(),
  state: {
    diagramName: 'Example diagram',
    loadedSubsystems: new Map<string, unknown>(),
  },
}));
//=============================================================================
vi.mock('./state.js', () => ({ state: mocks.state }));
vi.mock('./file-operations.js', () => ({
  serializeDiagram: mocks.serializeDiagram,
  toJSON: mocks.toJSON,
  parseDiagram: mocks.parseDiagram,
  sanitizeFilename: mocks.sanitizeFilename,
}));
vi.mock('./diagram-handlers.js', () => ({ loadDiagram: mocks.loadDiagram }));
vi.mock('./diagnostics-service.js', () => ({
  clearDocumentDiagnostics: mocks.clearDocumentDiagnostics,
}));
vi.mock('../utils/i18n.js', () => ({
  t: (text: string, values?: Record<string, unknown>) =>
    values ? text.replace(/\{(\w+)\}/g, (_match, name) => String(values[name] ?? '')) : text,
}));
vi.mock('./native-rpc.js', () => ({ nflowRpc: mocks.nflowRpc }));
vi.mock('./file-dialogs.js', () => ({ chooseDirectoryViaDialog: mocks.chooseDirectoryViaDialog }));
vi.mock('./block-library-handlers.js', () => ({ renderBlockLibrary: mocks.renderBlockLibrary }));
vi.mock('./event-context.js', () => ({
  _setStatus: mocks.setStatus,
  buildCodegenDiagramPayload: mocks.buildCodegenDiagramPayload,
  buildSubsystemSpec: mocks.buildSubsystemSpec,
}));
import { initFileActions } from './file-actions';
//=============================================================================
class TestFileReader {
  result: string | null = null;
  onload: (() => void) | null = null;

  readAsText(file: File): void {
    this.result = `contents:${file.name}`;
    queueMicrotask(() => this.onload?.());
  }
}
async function flush(): Promise<void> {
  for (let i = 0; i < 4; i += 1) await Promise.resolve();
}
function refs(): any {
  return { statusEl: document.createElement('div'), simDt: document.getElementById('simDt') };
}
function setFiles(input: HTMLInputElement, files: File[]): void {
  Object.defineProperty(input, 'files', { configurable: true, value: files });
}
//=============================================================================
beforeEach(() => {
  document.body.innerHTML = `
    <button id="codegenBtn"></button><select id="codegenLang"><option value="cpp">cpp</option></select>
    <input id="codegenIncludeMain" type="checkbox" checked><input id="codegenBuildAfterGen" type="checkbox" checked>
    <input id="simDt" value="0.025"><pre id="debugLog"></pre>
    <button id="saveBtn"></button><button id="loadBtn"></button><input id="loadInput" type="file">
    <button id="loadSubsystemBtn"></button><input id="loadSubsystemInput" type="file">
  `;
  mocks.state.diagramName = 'Example diagram';
  mocks.state.loadedSubsystems.clear();
  mocks.serializeDiagram.mockReturnValue({ version: 1 });
  mocks.toJSON.mockReturnValue('{"version":1}');
  mocks.sanitizeFilename.mockImplementation((name: string) => name.replaceAll(' ', '-'));
  mocks.buildCodegenDiagramPayload.mockReturnValue({ blocks: [{ id: 'a' }], connections: [] });
  mocks.buildSubsystemSpec.mockReturnValue({ name: 'Reusable subsystem' });
  mocks.chooseDirectoryViaDialog.mockResolvedValue({ success: true, path: '/tmp/out' });
  mocks.nflowRpc.mockResolvedValue(
    JSON.stringify({ success: true, dir: '/tmp/out', buildSuccess: true })
  );
  mocks.loadDiagram.mockResolvedValue(undefined);
  vi.stubGlobal('FileReader', TestFileReader);
});
//=============================================================================
afterEach(() => {
  document.body.innerHTML = '';
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
  vi.clearAllMocks();
});
//=============================================================================
describe('file actions', () => {
  it('generates code into a chosen directory and reports warnings and a successful build', async () => {
    mocks.nflowRpc.mockResolvedValueOnce(
      JSON.stringify({
        success: true,
        dir: '/tmp/generated',
        warnings: ['deprecated block'],
        buildSuccess: true,
      })
    );
    initFileActions(refs());

    document.getElementById('codegenBtn')!.click();
    await flush();

    expect(mocks.nflowRpc).toHaveBeenCalledWith(
      'nflow.codegen.generateToDir',
      expect.objectContaining({ destinationDirectory: '/tmp/out' })
    );
    expect(document.getElementById('debugLog')!.textContent).toContain('warning: deprecated block');
    expect(document.getElementById('debugLog')!.textContent).toContain('build succeeded');
    expect(mocks.setStatus).toHaveBeenCalledWith(expect.anything(), 'Build succeeded', 'success');
  });

  it('does not invoke code generation when the folder picker is canceled', async () => {
    mocks.chooseDirectoryViaDialog.mockResolvedValueOnce({ success: false });
    initFileActions(refs());

    document.getElementById('codegenBtn')!.click();
    await flush();

    expect(mocks.nflowRpc).not.toHaveBeenCalled();
    expect(document.getElementById('debugLog')!.textContent).toContain('[codegen] canceled');
  });

  it('saves a sanitized download and loads both a diagram and a reusable subsystem', async () => {
    const createObjectURL = vi.fn(() => 'blob:test');
    const revokeObjectURL = vi.fn();
    vi.stubGlobal('URL', { createObjectURL, revokeObjectURL });
    const anchorClick = vi
      .spyOn(HTMLAnchorElement.prototype, 'click')
      .mockImplementation(() => undefined);
    initFileActions(refs());

    document.getElementById('saveBtn')!.click();
    expect(mocks.serializeDiagram).toHaveBeenCalledWith(mocks.state);
    expect(createObjectURL).toHaveBeenCalledOnce();
    expect(anchorClick).toHaveBeenCalledOnce();
    expect(revokeObjectURL).toHaveBeenCalledWith('blob:test');

    const loadInput = document.getElementById('loadInput') as HTMLInputElement;
    setFiles(loadInput, [new File(['diagram'], 'model.nflow')]);
    loadInput.dispatchEvent(new Event('change'));
    await flush();
    expect(mocks.parseDiagram).toHaveBeenCalledWith('contents:model.nflow', 'model.nflow');
    expect(mocks.clearDocumentDiagnostics).toHaveBeenCalledOnce();
    expect(mocks.loadDiagram).toHaveBeenCalledOnce();

    const subsystemInput = document.getElementById('loadSubsystemInput') as HTMLInputElement;
    setFiles(subsystemInput, [new File(['block'], 'library.nblock')]);
    subsystemInput.dispatchEvent(new Event('change'));
    await flush();
    expect(mocks.renderBlockLibrary).toHaveBeenCalledOnce();
    expect(mocks.state.loadedSubsystems.get('reusable-subsystem')).toEqual({
      name: 'Reusable subsystem',
    });
  });
});
//=============================================================================
