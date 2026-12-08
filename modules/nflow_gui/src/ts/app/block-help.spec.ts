//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { beforeEach, expect, test, vi } from 'vitest';
//=============================================================================
const mocks = vi.hoisted(() => ({
  manifests: new Map<string, Record<string, unknown>>(),
  rpc: vi.fn(),
  status: vi.fn(),
  armed: vi.fn(() => false),
  openWindow: vi.fn(),
}));
//=============================================================================
vi.mock('./library-loader.js', () => ({
  getDiscoveredManifests: () => mocks.manifests,
}));
//=============================================================================
vi.mock('./native-rpc.js', () => ({ nflowRpc: mocks.rpc }));
vi.mock('./status-service.js', () => ({ pushStatus: mocks.status }));
vi.mock('./help-window.js', () => ({
  isNflowHelpWindowArmed: mocks.armed,
  openNflowHelpWindow: mocks.openWindow,
}));
import { blockHelpTopic, openBlockHelp, openDocumentation, openHelpTopic } from './block-help.js';
//=============================================================================
beforeEach(() => {
  mocks.manifests.clear();
  mocks.rpc.mockReset();
  mocks.status.mockReset();
  mocks.armed.mockReset();
  mocks.armed.mockReturnValue(false);
  mocks.openWindow.mockReset();
});
//=============================================================================
test('builds a documentation topic from a block type', () => {
  expect(blockHelpTopic({ type: 'Gain' })).toBe('block:Gain');
  expect(blockHelpTopic({ type: 'DashboardScope' })).toBe('block:DashboardScope');
  expect(blockHelpTopic({ type: '' })).toBeNull();
  expect(blockHelpTopic({ type: "Gain')" })).toBeNull();
});
//=============================================================================
test('resolves a namespaced type through its manifest', () => {
  mocks.manifests.set('builtin.math', { blocks: [{ type: 'Gain' }] });
  expect(blockHelpTopic({ type: 'nflow.builtin.math.Gain' })).toBe('block:Gain');
});
//=============================================================================
test('opens block help through the dedicated RPC method', async () => {
  mocks.rpc.mockResolvedValue({ success: true, topic: 'block:Gain' });

  await expect(openBlockHelp({ type: 'Gain' })).resolves.toBe(true);

  expect(mocks.rpc).toHaveBeenCalledWith('nflow.help.open', { topic: 'block:Gain' });
  expect(mocks.status).toHaveBeenCalledWith(
    expect.objectContaining({ level: 'success', message: 'Block help opened' })
  );
});
//=============================================================================
test('passes the canonical built-in help page for a discovered block', async () => {
  mocks.manifests.set('builtin.source', {
    _dir: 'source',
    blocks: [{ type: 'CounterFree-Running' }],
  });
  mocks.rpc.mockResolvedValue({ success: true, topic: 'block:CounterFree-Running' });

  await expect(openBlockHelp({ type: 'CounterFree-Running' })).resolves.toBe(true);

  expect(mocks.rpc).toHaveBeenCalledWith('nflow.help.open', {
    topic: 'block:CounterFree-Running',
    page: './nflow_blocks/source/CounterFree-Running.html',
  });
});
//=============================================================================
test('reports a rejected documentation request', async () => {
  mocks.rpc.mockRejectedValue(new Error('not available'));

  await expect(openBlockHelp({ type: 'Gain' })).resolves.toBe(false);

  expect(mocks.status).toHaveBeenCalledWith(
    expect.objectContaining({ level: 'error', message: expect.stringContaining('not available') })
  );
});
//=============================================================================
test('opens the documentation home in the shared help window when armed', async () => {
  mocks.armed.mockReturnValue(true);

  await expect(openDocumentation()).resolves.toBe(true);

  expect(mocks.openWindow).toHaveBeenCalledWith({});
  expect(mocks.rpc).not.toHaveBeenCalled();
  expect(mocks.status).toHaveBeenCalledWith(
    expect.objectContaining({ level: 'success', message: 'Documentation opened' })
  );
});
//=============================================================================
test('skips the documentation window when it is not armed', async () => {
  await expect(openDocumentation()).resolves.toBe(false);

  expect(mocks.openWindow).not.toHaveBeenCalled();
});
//=============================================================================
test('opens a validated general help topic and rejects unsafe topics', async () => {
  mocks.rpc.mockResolvedValue({ success: true, topic: 'nflow_workspace' });

  await expect(openHelpTopic('nflow_workspace')).resolves.toBe(true);
  await expect(openHelpTopic("doc('unexpected')")).resolves.toBe(false);

  expect(mocks.rpc).toHaveBeenCalledTimes(1);
  expect(mocks.rpc).toHaveBeenCalledWith('nflow.help.open', { topic: 'nflow_workspace' });
});
//=============================================================================
