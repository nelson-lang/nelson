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
  buildBlockLibrary: vi.fn(),
  emitAppEvent: vi.fn(),
  initLibraries: vi.fn(),
  loadAllDiscovered: vi.fn(),
  mountLibraryManager: vi.fn(),
  onNFlowPush: vi.fn(),
  refreshBlockTemplates: vi.fn(),
  renderBlockLibrary: vi.fn(),
  replaceExternalManifests: vi.fn(),
  setBlockLibrary: vi.fn(),
}));
//=============================================================================
vi.mock('./native-rpc.js', () => ({ onNFlowPush: mocks.onNFlowPush }));
vi.mock('./library-manager.js', () => ({ mountLibraryManager: mocks.mountLibraryManager }));
vi.mock('./block-library-handlers.js', () => ({
  renderBlockLibrary: mocks.renderBlockLibrary,
  setBlockLibrary: mocks.setBlockLibrary,
}));
vi.mock('./app-events.js', () => ({ emitAppEvent: mocks.emitAppEvent }));
vi.mock('./library-loader.js', () => ({
  buildBlockLibrary: mocks.buildBlockLibrary,
  initLibraries: mocks.initLibraries,
  loadAllDiscovered: mocks.loadAllDiscovered,
  replaceExternalManifests: mocks.replaceExternalManifests,
}));
vi.mock('../render/render.js', () => ({ refreshBlockTemplates: mocks.refreshBlockTemplates }));
import { startLibraries } from './library-startup.js';
//=============================================================================
type NFlowWindow = Window & {
  __nf_init_libraries_promise?: Promise<void>;
  __nf_lib_ready_promise?: Promise<void>;
  __nf_loadLibraryManifests?: (manifests: unknown[]) => Promise<void>;
};
const nflowWindow = window as NFlowWindow;
beforeEach(() => {
  delete nflowWindow.__nf_init_libraries_promise;
  delete nflowWindow.__nf_lib_ready_promise;
  delete nflowWindow.__nf_loadLibraryManifests;
  mocks.initLibraries.mockResolvedValue(undefined);
  mocks.loadAllDiscovered.mockResolvedValue(undefined);
  mocks.buildBlockLibrary.mockReturnValue([{ label: 'Core', blocks: [] }]);
  mocks.onNFlowPush.mockReturnValue(() => undefined);
  const container = document.createElement('div');
  container.id = 'libraryManager';
  document.body.appendChild(container);
});
//=============================================================================
afterEach(() => {
  document.getElementById('libraryManager')?.remove();
  delete nflowWindow.__nf_init_libraries_promise;
  delete nflowWindow.__nf_lib_ready_promise;
  delete nflowWindow.__nf_loadLibraryManifests;
  vi.clearAllMocks();
});
//=============================================================================
describe('startLibraries', () => {
  it('initializes the library palette and accepts host-injected manifests', async () => {
    await startLibraries();

    expect(mocks.emitAppEvent).toHaveBeenCalledWith('nf-libraries-start');
    expect(mocks.initLibraries).toHaveBeenCalledOnce();
    expect(mocks.setBlockLibrary).toHaveBeenCalledWith([{ label: 'Core', blocks: [] }]);
    expect(mocks.refreshBlockTemplates).toHaveBeenCalledOnce();
    expect(mocks.renderBlockLibrary).toHaveBeenCalledOnce();
    expect(mocks.mountLibraryManager).toHaveBeenCalledWith(
      document.getElementById('libraryManager')
    );
    expect(nflowWindow.__nf_lib_ready_promise).toBeInstanceOf(Promise);

    await nflowWindow.__nf_loadLibraryManifests?.([
      '{"id":"external.one"}',
      { id: 'external.two' },
      '{not-json}',
    ]);
    expect(mocks.replaceExternalManifests).toHaveBeenCalledWith([
      { id: 'external.one' },
      { id: 'external.two' },
    ]);
    expect(mocks.loadAllDiscovered).toHaveBeenCalledOnce();
    expect(mocks.buildBlockLibrary).toHaveBeenCalledTimes(2);
    expect(mocks.refreshBlockTemplates).toHaveBeenCalledTimes(2);
  });
});
//=============================================================================
