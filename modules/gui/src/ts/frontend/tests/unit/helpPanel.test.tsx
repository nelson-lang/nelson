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
import { HELP_TOPIC_EVENT, HelpPanel } from '../../src/panels/HelpPanel';
//=============================================================================
const mocks = vi.hoisted(() => ({ rpc: vi.fn() }));
vi.mock('../../src/rpc/client', () => ({ rpc: mocks.rpc }));
//=============================================================================
let root: Root;
let host: HTMLDivElement;
const originalFetch = globalThis.fetch;
async function flush(): Promise<void> {
  for (let i = 0; i < 4; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
function topic(detail: { topic?: string; open?: string; search?: string }): void {
  act(() => window.dispatchEvent(new CustomEvent(HELP_TOPIC_EVENT, { detail })));
}
//=============================================================================
beforeEach(() => {
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
  mocks.rpc.mockImplementation((method: string) => {
    if (method === 'help.lang') return Promise.resolve({ lang: 'en_US' });
    return Promise.resolve({});
  });
});
//=============================================================================
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  globalThis.fetch = originalFetch;
  vi.clearAllMocks();
});
//=============================================================================
describe('HelpPanel', () => {
  it('opens a built-in documentation topic in the service-worker viewer', async () => {
    const fetch = vi
      .fn<typeof globalThis.fetch>()
      .mockResolvedValueOnce(
        new Response('[]', { status: 200, headers: { 'content-type': 'application/json' } })
      )
      .mockResolvedValueOnce(
        new Response(JSON.stringify([{ title: 'plot', url: 'graphics/plot.html' }]), {
          status: 200,
          headers: { 'content-type': 'application/json' },
        })
      );
    globalThis.fetch = fetch;
    await act(async () => root.render(<HelpPanel />));
    await flush();
    expect(host.querySelector('iframe')?.getAttribute('src')).toContain('help/en_US/index.html');

    topic({ topic: 'plot' });
    await flush();
    expect(host.querySelector('iframe')?.getAttribute('src')).toContain(
      'open=graphics%2Fplot.html'
    );
  });

  it('falls back to the engine documentation when the viewer is unavailable', async () => {
    globalThis.fetch = vi
      .fn<typeof globalThis.fetch>()
      .mockResolvedValue(
        new Response('<html />', { status: 200, headers: { 'content-type': 'text/html' } })
      );
    mocks.rpc.mockImplementation((method: string) => {
      if (method === 'help.lang') return Promise.resolve({ lang: 'en_US' });
      if (method === 'help.document') {
        return Promise.resolve({
          path: '/toolbox/help/topic.html',
          html: '<h1>Toolbox topic</h1>',
          title: 'Toolbox topic',
        });
      }
      return Promise.resolve({});
    });
    await act(async () => root.render(<HelpPanel />));
    await flush();
    expect(host.textContent).toContain('Type a function name');

    topic({ topic: 'toolbox.topic' });
    await flush();
    const frame = host.querySelector('iframe');
    expect(frame?.getAttribute('srcdoc')).toContain('Toolbox topic');
    expect(mocks.rpc).toHaveBeenCalledWith('help.document', { name: 'toolbox.topic' });
  });

  it('renders text help and follows a See also link after the rich fallback fails', async () => {
    globalThis.fetch = vi.fn<typeof globalThis.fetch>().mockRejectedValue(new Error('offline'));
    mocks.rpc.mockImplementation((method: string, params?: { name?: string }) => {
      if (method === 'help.lang') return Promise.resolve({ lang: 'en_US' });
      if (method === 'help.document') return Promise.reject(new Error('not installed'));
      if (method === 'help.text' && params?.name === 'topic') {
        return Promise.resolve({ text: 'Topic text\nSee also: sibling.' });
      }
      if (method === 'help.text' && params?.name === 'sibling') {
        return Promise.resolve({ text: 'Sibling text' });
      }
      return Promise.resolve({});
    });
    await act(async () => root.render(<HelpPanel />));
    await flush();

    topic({ topic: 'topic' });
    await flush();
    expect(host.textContent).toContain('Topic text');
    const sibling = host.querySelector<HTMLAnchorElement>('.help-link');
    expect(sibling?.textContent).toBe('sibling');
    act(() => sibling!.click());
    await flush();
    expect(host.textContent).toContain('Sibling text');
  });
});
//=============================================================================
