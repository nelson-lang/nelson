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
  backendArgs: [] as unknown[],
  createClient: vi.fn(),
  installBackend: vi.fn(() => vi.fn()),
  installProxyClient: vi.fn(() => vi.fn()),
  installProxyHost: vi.fn(() => vi.fn()),
  initializeStorage: vi.fn(),
  isolate: vi.fn(),
  loadCapabilities: vi.fn(),
  loadManifest: vi.fn(),
  render: vi.fn(),
  schedule: vi.fn(),
  shouldUseProxy: false,
  zoomLock: vi.fn(),
}));
//=============================================================================
vi.mock('@nelson/wasm-client', () => ({ createNelsonWorkerClient: mocks.createClient }));
vi.mock('../../src/App', () => ({ App: () => <div>App</div> }));
vi.mock('react-dom/client', () => ({ default: { createRoot: () => ({ render: mocks.render }) } }));
vi.mock('../../src/desktop/browserZoom', () => ({ installBrowserZoomLock: mocks.zoomLock }));
vi.mock('../../src/desktop/persistentStorage', () => ({
  initializePersistentStorage: mocks.initializeStorage,
}));
vi.mock('../../src/rpc/client', () => ({ installLocalRpcBackend: mocks.installBackend }));
vi.mock('../../src/desktop/helpIndex', () => ({ primeHelpIndex: vi.fn() }));
vi.mock('../../src/desktop/helpWindow', () => ({ closeHelpWindow: vi.fn() }));
vi.mock('../../src/wasm/WasmDesktopBackend', () => ({
  WASM_HELP_CACHE_ROOT: '/workspace/help',
  WasmDesktopBackend: class {
    constructor(...args: unknown[]) {
      mocks.backendArgs = args;
    }
  },
}));
vi.mock('../../src/wasm/crossOriginIsolation', () => ({
  ensureCrossOriginIsolation: mocks.isolate,
}));
vi.mock('../../src/wasm/windowRpcProxy', () => ({
  installOpenerRpcProxyClient: mocks.installProxyClient,
  installOpenerRpcProxyHost: mocks.installProxyHost,
  shouldUseOpenerRpcProxy: () => mocks.shouldUseProxy,
}));
vi.mock('../../src/wasm/runtimeManifest', () => ({
  browserManifestFileNames: () => [],
  loadBrowserManifest: mocks.loadManifest,
  loadRuntimeCapabilities: mocks.loadCapabilities,
  startupDownloadPlan: () => ({ wasmBytes: 10, resourceBytes: 20 }),
}));
vi.mock('../../src/wasm/runtimeUrls', () => ({
  resolveVersionedAssetUrl: (path: string) => `https://example.test/${path}`,
  resolveWasmRuntimeUrls: () => ({ workerUrl: 'worker', moduleUrl: 'module', wasmUrl: 'wasm' }),
}));
vi.mock('../../src/desktop/startupUrlActions', () => ({
  scheduleStartupUrlActions: mocks.schedule,
}));
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('__NELSON_WASM_NFLOW__', false);
  vi.stubGlobal('__NELSON_WASM_NMM__', false);
  document.body.innerHTML = '<div id="root"></div>';
  mocks.initializeStorage.mockResolvedValue(undefined);
  mocks.backendArgs = [];
  mocks.isolate.mockResolvedValue(undefined);
  mocks.loadManifest.mockResolvedValue({ delivery: { onDemand: [] } });
  mocks.loadCapabilities.mockResolvedValue({});
  mocks.createClient.mockResolvedValue({
    evaluate: vi.fn(() => Promise.resolve()),
    peers: 0,
    role: 'dedicated',
  });
  mocks.shouldUseProxy = false;
});
afterEach(() => {
  document.body.replaceChildren();
  vi.unstubAllGlobals();
  vi.clearAllMocks();
  vi.resetModules();
});
//=============================================================================
describe('Wasm entry point', () => {
  it('starts the worker backend, initializes storage, and renders the desktop', async () => {
    await import('../../src/wasm/main');
    for (let i = 0; i < 4; i += 1) {
      await new Promise((resolve) => setTimeout(resolve, 0));
    }
    expect(mocks.zoomLock).toHaveBeenCalledOnce();
    expect(mocks.isolate).toHaveBeenCalledOnce();
    expect(mocks.createClient).toHaveBeenCalledWith(
      expect.objectContaining({ wasmUrl: 'wasm', onProgress: expect.any(Function) })
    );
    expect(mocks.installBackend).toHaveBeenCalledOnce();
    expect(mocks.installProxyHost).toHaveBeenCalledOnce();
    expect(mocks.initializeStorage).toHaveBeenCalledOnce();
    expect(mocks.render).toHaveBeenCalled();
    expect(mocks.schedule).toHaveBeenCalledWith(window.location.href);
  });

  it('uses the opener proxy instead of a second worker in satellite windows', async () => {
    mocks.shouldUseProxy = true;
    await import('../../src/wasm/main');
    for (let i = 0; i < 4; i += 1) {
      await new Promise((resolve) => setTimeout(resolve, 0));
    }
    expect(mocks.installProxyClient).toHaveBeenCalledOnce();
    expect(mocks.createClient).not.toHaveBeenCalled();
    expect(mocks.initializeStorage).toHaveBeenCalledOnce();
    expect(mocks.render).toHaveBeenCalled();
  });

  it('passes optional delivery URLs to the backend and protects an owner with peers', async () => {
    vi.stubGlobal('__NELSON_WASM_NFLOW__', true);
    vi.stubGlobal('__NELSON_WASM_NMM__', true);
    mocks.loadManifest.mockResolvedValue({
      delivery: { onDemand: [{ id: 'runtime-resources' }] },
    });
    mocks.createClient.mockResolvedValue({
      evaluate: vi.fn(() => Promise.reject(new Error('optional cache setup failed'))),
      peers: 2,
      role: 'owner',
    });
    await import('../../src/wasm/main');
    for (let i = 0; i < 4; i += 1) {
      await new Promise((resolve) => setTimeout(resolve, 0));
    }
    expect(mocks.backendArgs[1]).toMatchObject({
      examplesUrl: 'https://example.test/./examples/index.html',
      nflowUrl: 'https://example.test/./nflow/index.html',
      packageManagerUrl: 'https://example.test/./nmm/index.html',
      runtimeResourcesUrl: 'https://example.test/./runtime-resources/index.json',
    });
    const event = new Event('beforeunload', { cancelable: true });
    window.dispatchEvent(event);
    expect(event.defaultPrevented).toBe(true);
  });
});
//=============================================================================
