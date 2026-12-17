//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import React from 'react';
import ReactDOM from 'react-dom/client';
import { createNelsonWorkerClient, type NelsonLoadingProgress } from '@nelson/wasm-client';
import { App } from '../App';
import { installBrowserZoomLock } from '../desktop/browserZoom';
import { initializePersistentStorage } from '../desktop/persistentStorage';
import { installLocalRpcBackend } from '../rpc/client';
import { primeHelpIndex } from '../desktop/helpIndex';
import { closeHelpWindow } from '../desktop/helpWindow';
import { WasmDesktopBackend, WASM_HELP_CACHE_ROOT } from './WasmDesktopBackend';
import { ensureCrossOriginIsolation } from './crossOriginIsolation';
import {
  installOpenerRpcProxyClient,
  installOpenerRpcProxyHost,
  shouldUseOpenerRpcProxy,
} from './windowRpcProxy';
import {
  browserManifestFileNames,
  loadBrowserManifest,
  loadRuntimeCapabilities,
  startupDownloadPlan,
  type StartupDownloadPlan,
} from './runtimeManifest';
import { resolveVersionedAssetUrl, resolveWasmRuntimeUrls } from './runtimeUrls';
import { scheduleStartupUrlActions } from '../desktop/startupUrlActions';
import { ensureFigureFonts } from '../figureFonts';
import '../styles.css';
import '../console.css';
import '../panels.css';
import '../dialogs.css';
import '../shell.css';
import '@xterm/xterm/css/xterm.css';
import 'dockview-react/dist/styles/dockview.css';
//=============================================================================
const root = ReactDOM.createRoot(document.getElementById('root') as HTMLElement);
const figureFontsReady = ensureFigureFonts();
let downloadPlan: StartupDownloadPlan = {};
const bundleUrl = import.meta.url;
function browserAssetUrl(path: string): string {
  return resolveVersionedAssetUrl(path, window.location.href, bundleUrl);
}
//=============================================================================
function loadingPercentage(progress: NelsonLoadingProgress): number {
  const ratio =
    progress.total && progress.loaded !== undefined
      ? Math.max(0, Math.min(1, progress.loaded / progress.total))
      : 0;
  const wasmBytes = downloadPlan.wasmBytes ?? 0;
  const resourceBytes = downloadPlan.resourceBytes ?? 0;
  const transferBytes = wasmBytes + resourceBytes;
  if (transferBytes > 0) {
    const wasmWeight = (90 * wasmBytes) / transferBytes;
    const resourceWeight = (90 * resourceBytes) / transferBytes;
    if (progress.phase === 'wasm') return 5 + ratio * wasmWeight;
    if (progress.phase === 'resources') return 5 + wasmWeight + ratio * resourceWeight;
  }
  if (progress.phase === 'wasm') return 10 + ratio * 60;
  if (progress.phase === 'resources') return 70 + ratio * 24;
  if (progress.phase === 'ready') return 100;
  return 95;
}
//=============================================================================
function hasRuntimeResourcesGroup(deploymentManifest: {
  delivery?: { onDemand?: unknown };
}): boolean {
  const groups = deploymentManifest.delivery?.onDemand;
  if (!Array.isArray(groups)) return false;
  return groups.some((group) => {
    if (!group || typeof group !== 'object') return false;
    const candidate = group as { id?: unknown; trigger?: unknown };
    return candidate.id === 'runtime-resources' || candidate.trigger === 'runtime-resources';
  });
}
//=============================================================================
function showLoading(progress: NelsonLoadingProgress): void {
  const percentage = loadingPercentage(progress);
  root.render(
    <main className="wasm-loading" aria-busy="true">
      <div className="wasm-loading__card">
        <div className="wasm-loading__title">Nelson WebAssembly</div>
        <progress aria-label="Runtime download" max="100" value={percentage} />
        <div className="wasm-loading__status" aria-live="polite">
          {progress.label}
          {progress.total && progress.loaded !== undefined
            ? ` — ${Math.round((progress.loaded / progress.total) * 100)}%`
            : '…'}
        </div>
      </div>
    </main>
  );
}
//=============================================================================
async function start(): Promise<void> {
  installBrowserZoomLock();
  if (shouldUseOpenerRpcProxy()) {
    showLoading({
      phase: 'ready',
      label: 'Connecting to Nelson desktop window',
      loaded: 1,
      total: 1,
    });
    const removeProxy = installOpenerRpcProxyClient();
    window.addEventListener('pagehide', removeProxy, { once: true });
    await initializePersistentStorage();
    await figureFontsReady.catch((error) => console.warn('Figure fonts could not load:', error));
    root.render(
      <React.StrictMode>
        <App />
      </React.StrictMode>
    );
    return;
  }
  showLoading({ phase: 'wasm', label: 'Preparing browser isolation', loaded: 0 });
  await ensureCrossOriginIsolation(browserAssetUrl('./nelson-coi-serviceworker.js'), (label) =>
    showLoading({ phase: 'wasm', label, loaded: 0 })
  );
  showLoading({ phase: 'wasm', label: 'Starting WebAssembly Worker', loaded: 0 });
  const manifestUrl = browserAssetUrl('./manifest.json');
  const capabilityManifestUrl = browserAssetUrl('./capabilities.json');
  const [deploymentManifest, runtimeCapabilities] = await Promise.all([
    loadBrowserManifest(manifestUrl),
    loadRuntimeCapabilities(capabilityManifestUrl),
  ]);
  const runtimeUrls = resolveWasmRuntimeUrls(
    window.location.href,
    bundleUrl,
    browserManifestFileNames(deploymentManifest)
  );
  downloadPlan = startupDownloadPlan(deploymentManifest, manifestUrl, runtimeUrls.wasmUrl);
  const client = await createNelsonWorkerClient({
    ...runtimeUrls,
    wasmBytes: downloadPlan.wasmBytes,
    runtimeCapabilities,
    onProgress: showLoading,
  });
  // Keep the engine's help cache in a directory the worker file API can serve (below
  // /workspace), so help deployed by an interactive `nmm install` lands where the doc
  // viewer reads it. The engine default (prefdir()/help) is /preferences here, which the
  // viewer cannot read. Set once at startup so every path (terminal nmm, package manager,
  // viewer) agrees on one readable cache.
  await client
    .evaluate(`setenv('NELSON_HELP_CACHE_DIR', '${WASM_HELP_CACHE_ROOT}');`)
    .catch(() => undefined);
  const nflowUrl = __NELSON_WASM_NFLOW__ ? browserAssetUrl('./nflow/index.html') : undefined;
  const examplesUrl = browserAssetUrl('./examples/index.html');
  const packageManagerUrl = __NELSON_WASM_NMM__ ? browserAssetUrl('./nmm/index.html') : undefined;
  const runtimeResourcesUrl = hasRuntimeResourcesGroup(deploymentManifest)
    ? browserAssetUrl('./runtime-resources/index.json')
    : undefined;
  const removeBackend = installLocalRpcBackend(
    new WasmDesktopBackend(client, {
      nflowUrl,
      packageManagerUrl,
      examplesUrl,
      runtimeResourcesUrl,
      runtimeCapabilities,
      deploymentManifest,
      downloadPlan,
      openExternal: (url) => window.open(url, '_blank', 'noopener'),
    })
  );
  const removeProxyHost = installOpenerRpcProxyHost();
  // Other pages (NFlow editor, satellite windows) may run on this page's
  // engine: closing it would drop their base workspace, so ask first.
  window.addEventListener('beforeunload', (event) => {
    if (client.role === 'owner' && client.peers > 0) {
      event.preventDefault();
      event.returnValue = '';
    }
  });
  window.addEventListener('pagehide', removeBackend, { once: true });
  window.addEventListener('pagehide', removeProxyHost, { once: true });
  // The dedicated help window must not outlive the desktop that opened it.
  window.addEventListener('pagehide', closeHelpWindow, { once: true });
  // Warm the help language + search index so the dedicated help window can open
  // the right page synchronously from a later gesture (toolbar button, doc, …).
  primeHelpIndex();
  await initializePersistentStorage();
  await figureFontsReady.catch((error) => console.warn('Figure fonts could not load:', error));
  root.render(
    <React.StrictMode>
      <App />
    </React.StrictMode>
  );
  scheduleStartupUrlActions(window.location.href);
}
//=============================================================================
function showStartError(message: string): void {
  root.render(
    <main className="wasm-start-error">
      <h1>Nelson WebAssembly could not start</h1>
      <pre>{message}</pre>
      <div style={{ marginTop: 24, display: 'flex', gap: 12 }}>
        <button
          type="button"
          onClick={() => window.location.reload()}
          style={{
            padding: '8px 20px',
            fontSize: 14,
            cursor: 'pointer',
            border: '1px solid #555',
            borderRadius: 4,
            background: '#2f80ed',
            color: '#fff',
          }}
        >
          Retry
        </button>
        <button
          type="button"
          onClick={() => {
            if ('caches' in window) {
              void caches.keys().then((names) => Promise.all(names.map((n) => caches.delete(n))));
            }
            if ('serviceWorker' in navigator) {
              void navigator.serviceWorker
                .getRegistrations()
                .then((regs) => regs.forEach((r) => r.unregister()));
            }
            setTimeout(() => window.location.reload(), 500);
          }}
          style={{
            padding: '8px 20px',
            fontSize: 14,
            cursor: 'pointer',
            border: '1px solid #555',
            borderRadius: 4,
            background: '#333',
            color: '#e7e7e7',
          }}
        >
          Clear cache &amp; retry
        </button>
      </div>
    </main>
  );
}
//=============================================================================
const MAX_START_RETRIES = 2;
showLoading({ phase: 'wasm', label: 'Loading browser interface', loaded: 0 });
void (async () => {
  let lastError: unknown;
  for (let attempt = 0; attempt <= MAX_START_RETRIES; attempt++) {
    try {
      await start();
      return;
    } catch (error) {
      lastError = error;
      const isFetchError = error instanceof TypeError && /fetch/i.test(error.message);
      if (!isFetchError || attempt === MAX_START_RETRIES) break;
      showLoading({
        phase: 'wasm',
        label: `Network error, retrying (${attempt + 1}/${MAX_START_RETRIES})`,
        loaded: 0,
      });
      await new Promise((resolve) => setTimeout(resolve, 1500 * (attempt + 1)));
    }
  }
  const message =
    lastError instanceof Error
      ? lastError.message
      : typeof lastError === 'object'
        ? JSON.stringify(lastError)
        : String(lastError);
  showStartError(message);
})();
//=============================================================================
