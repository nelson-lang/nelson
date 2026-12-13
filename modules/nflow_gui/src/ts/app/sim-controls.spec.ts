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
const controller = vi.hoisted(() => ({
  phase: 'idle',
  start: vi.fn(async () => undefined),
  stop: vi.fn(async () => undefined),
  togglePause: vi.fn(async () => undefined),
  subscribe: vi.fn(),
}));
vi.mock('../sim/sim-controller.js', () => ({
  createSimController: () => controller,
  SIM_CONTROL_TIMEOUT_MS: 1000,
}));
vi.mock('../sim/sim.js', () => ({ simulate: vi.fn(), renderScope: vi.fn() }));
//=============================================================================
import { handleMenuAction } from './menu-handlers.js';
import { initSimulationControls, runSimulationAction } from './sim-controls.js';
import type { EventRefs } from './event-context.js';
//=============================================================================
const refs = {
  statusEl: null,
  runtimeInput: null,
  renderInspector: vi.fn(),
  updateStatusBar: vi.fn(),
} as unknown as EventRefs;
//=============================================================================
beforeEach(() => {
  controller.phase = 'idle';
  controller.start.mockClear();
  controller.stop.mockClear();
  controller.togglePause.mockClear();
});
//=============================================================================
test('runs the simulation from its buttons and from the menus by one way', async () => {
  // nothing to run before the controls exist
  runSimulationAction('run');
  expect(controller.start).not.toHaveBeenCalled();

  document.body.innerHTML = '<button id="playPauseBtn" data-action="run"></button>';
  initSimulationControls(refs);

  // a button of the page
  document.getElementById('playPauseBtn')?.click();
  await vi.waitFor(() => expect(controller.start).toHaveBeenCalledTimes(1));

  // the menu of the page and the native menu bar run an item by its action
  handleMenuAction('run');
  await vi.waitFor(() => expect(controller.start).toHaveBeenCalledTimes(2));

  // 'run' and 'pause' are one control: while a simulation runs both pause or resume it
  controller.phase = 'running';
  handleMenuAction('pause');
  handleMenuAction('run');
  await vi.waitFor(() => expect(controller.togglePause).toHaveBeenCalledTimes(2));
  expect(controller.start).toHaveBeenCalledTimes(2);

  handleMenuAction('stop');
  await vi.waitFor(() => expect(controller.stop).toHaveBeenCalledTimes(1));
  handleMenuAction('reset');
  await vi.waitFor(() => expect(controller.stop).toHaveBeenCalledTimes(2));
});
//=============================================================================
test('leaves a control of the simulation that is disabled alone', () => {
  document.body.innerHTML =
    '<button id="playPauseBtn" data-action="run" aria-disabled="true"></button>';
  document.getElementById('playPauseBtn')?.click();
  expect(controller.start).not.toHaveBeenCalled();
});
//=============================================================================
