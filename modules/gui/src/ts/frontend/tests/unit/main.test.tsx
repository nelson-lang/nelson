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
  initializeStorage: vi.fn(),
  loadTranslations: vi.fn(),
  render: vi.fn(),
  schedule: vi.fn(),
  whenReady: vi.fn(),
  zoomLock: vi.fn(),
}));
//=============================================================================
vi.mock('../../src/App', () => ({ App: () => <div>App</div> }));
vi.mock('../../src/desktop/persistentStorage', () => ({
  initializePersistentStorage: mocks.initializeStorage,
}));
vi.mock('../../src/desktop/browserZoom', () => ({ installBrowserZoomLock: mocks.zoomLock }));
vi.mock('../../src/desktop/startupUrlActions', () => ({
  scheduleStartupUrlActions: mocks.schedule,
}));
vi.mock('../../src/i18n', () => ({ loadTranslations: mocks.loadTranslations }));
vi.mock('../../src/rpc/client', () => ({
  onPush: () => () => undefined,
  rpc: () => Promise.resolve(undefined),
  whenBridgeReady: mocks.whenReady,
}));
vi.mock('react-dom/client', () => ({ default: { createRoot: () => ({ render: mocks.render }) } }));
//=============================================================================
beforeEach(() => {
  mocks.initializeStorage.mockResolvedValue(undefined);
  mocks.loadTranslations.mockResolvedValue(undefined);
  mocks.whenReady.mockResolvedValue(undefined);
  document.body.innerHTML = '<div id="root"></div>';
});
afterEach(() => {
  document.body.innerHTML = '';
  vi.clearAllMocks();
  vi.resetModules();
});
//=============================================================================
describe('web entry point', () => {
  it('waits for the bridge before it renders the application and starts URL actions', async () => {
    await import('../../src/main');
    await Promise.resolve();
    await Promise.resolve();
    expect(mocks.zoomLock).toHaveBeenCalledOnce();
    expect(mocks.initializeStorage).toHaveBeenCalledOnce();
    expect(mocks.loadTranslations).toHaveBeenCalledOnce();
    expect(mocks.render).toHaveBeenCalledOnce();
    expect(mocks.schedule).toHaveBeenCalledWith(window.location.href);
  });
});
//=============================================================================
