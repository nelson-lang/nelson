//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { defineConfig } from 'vitest/config';
//=============================================================================
// Shared dialog components live in the neutral webview module. Resolve without a
// Node builtin import (tsconfig scopes `types`); strip the Windows file-URL slash.
const dialogsAlias = new URL(
  '../../../../web_engine/frontend/dialogs',
  import.meta.url
).pathname.replace(/^\/([A-Za-z]:)/, '$1');
//=============================================================================
const nativeMenuAlias = new URL(
  '../../../../web_engine/frontend/native-menu',
  import.meta.url
).pathname.replace(/^\/([A-Za-z]:)/, '$1');
//=============================================================================
const assistantAlias = new URL(
  '../../../../web_engine/frontend/assistant',
  import.meta.url
).pathname.replace(/^\/([A-Za-z]:)/, '$1');
//=============================================================================
const exampleGalleryAlias = new URL(
  '../../../../web_engine/frontend/examples',
  import.meta.url
).pathname.replace(/^\/([A-Za-z]:)/, '$1');
//=============================================================================
const packageManagerAlias = new URL(
  '../../../../nmm_gui/frontend/src',
  import.meta.url
).pathname.replace(/^\/([A-Za-z]:)/, '$1');
//=============================================================================
const wasmClientAlias = new URL('./tests/mocks/wasm-client.ts', import.meta.url).pathname.replace(
  /^\/([A-Za-z]:)/,
  '$1'
);
//=============================================================================
const reactAlias = new URL('./node_modules/react', import.meta.url).pathname.replace(
  /^\/([A-Za-z]:)/,
  '$1'
);
//=============================================================================
// Mirror vite.config: configUrls.ts inlines etc/defaults.conf (?raw), above the
// frontend tree, so the transform server must be allowed to read the repo root.
const repositoryRoot = new URL('../../../../..', import.meta.url).pathname.replace(
  /^\/([A-Za-z]:)/,
  '$1'
);
//=============================================================================
// Unit tests (vitest). E2E lives separately under tests/e2e (Playwright).
export default defineConfig({
  server: { fs: { allow: [repositoryRoot] } },
  resolve: {
    dedupe: ['react', 'react-dom'],
    alias: {
      '@nelson/dialogs': dialogsAlias,
      '@nelson/assistant': assistantAlias,
      '@nelson/native-menu': nativeMenuAlias,
      '@nelson/example-gallery': exampleGalleryAlias,
      '@nelson/package-manager': packageManagerAlias,
      '@nelson/wasm-client': wasmClientAlias,
      react: reactAlias,
    },
  },
  // automatic JSX runtime (tsconfig "react-jsx") also for the shared components outside this tree
  esbuild: {
    jsx: 'automatic',
    jsxImportSource: 'react',
  },
  test: {
    environment: 'jsdom',
    execArgv: ['--no-experimental-webstorage'],
    globals: true,
    include: ['tests/unit/**/*.test.{ts,tsx}'],
    coverage: {
      provider: 'v8',
      include: ['src/**/*.{ts,tsx}'],
      // Declaration-only modules are checked by TypeScript, but contain no
      // executable JavaScript for V8 to instrument.
      exclude: [
        'src/**/*.test.ts',
        'src/**/*.test.tsx',
        'src/**/*.d.ts',
        'src/console/consolePanelTypes.ts',
        'src/panels/uihtmlProtocol.ts',
        'src/rpc/types.ts',
      ],
      reporter: ['html', 'lcov', 'text', 'json-summary'],
    },
  },
});
//=============================================================================
