//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { afterEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
const mocks = vi.hoisted(() => ({ installBootstrap: vi.fn() }));
//=============================================================================
vi.mock('../../src/panels/uihtmlBootstrap', () => ({
  installUiHtmlBootstrap: mocks.installBootstrap,
}));
import { renderRichHtml } from '../../src/console/richContent';
import { axesOfTreeNode } from '../../src/panels/figureTree';
import { initialContent } from '../../src/notebook/initialContent';
import { ensureCrossOriginIsolation } from '../../src/wasm/crossOriginIsolation';
//=============================================================================
afterEach(() => {
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
  vi.clearAllMocks();
  vi.resetModules();
  window.history.replaceState({}, '', '/');
});
//=============================================================================
describe('remaining standalone helpers', () => {
  it('sanitizes rich HTML, preserves safe links, and typesets inline math', () => {
    const rendered = renderRichHtml(
      '<script>alert(1)</script><a href="/docs">Docs</a><p>$x^2$</p>'
    );
    expect(rendered.querySelector('script')).toBeNull();
    expect(rendered.querySelector('a')?.getAttribute('target')).toBe('_blank');
    expect(rendered.querySelector('a')?.getAttribute('rel')).toBe('noopener noreferrer');
    expect(rendered.querySelector('.katex')).not.toBeNull();
  });

  it('finds an owning axes in the inspection tree and creates translated notebook content', () => {
    const tree = {
      handle: 1,
      type: 'figure',
      children: [
        { handle: 10, type: 'axes', children: [{ handle: 11, type: 'line', children: [] }] },
      ],
    };
    expect(axesOfTreeNode(tree, 10)).toBe(10);
    expect(axesOfTreeNode(tree, 11)).toBe(10);
    expect(axesOfTreeNode(tree, 999)).toBe(0);
    const blocks = initialContent();
    expect(blocks.some((block) => block.type === 'numberfield')).toBe(true);
    expect(blocks.some((block) => block.type === 'codecell')).toBe(true);
  });

  it('installs the isolation service worker when a secure page is not yet isolated', async () => {
    let isolated = false;
    const register = vi.fn(async () => {
      isolated = true;
      return {};
    });
    Object.defineProperty(window, 'crossOriginIsolated', {
      configurable: true,
      get: () => isolated,
    });
    Object.defineProperty(window, 'isSecureContext', { configurable: true, value: true });
    Object.defineProperty(navigator, 'serviceWorker', {
      configurable: true,
      value: { ready: Promise.resolve({}), register },
    });
    const status = vi.fn();
    await ensureCrossOriginIsolation('/coi.js', status);
    expect(status).toHaveBeenCalledWith('Preparing isolated browser session');
    expect(register).toHaveBeenCalledWith('/coi.js', { scope: './' });
  });

  it('runs the UIHTML bootstrap entry exactly once', async () => {
    await import('../../src/panels/uihtmlBootstrap.entry');
    expect(mocks.installBootstrap).toHaveBeenCalledOnce();
  });
});
//=============================================================================
