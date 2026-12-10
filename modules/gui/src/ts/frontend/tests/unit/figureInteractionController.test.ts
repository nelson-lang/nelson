//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it, vi } from 'vitest';
import {
  GESTURE_PRIORITY,
  claimGesture,
  createInteractionController,
  type InteractionSnapshot,
} from '../../src/panels/figureInteractionController';
//=============================================================================
describe('gesture priority table', () => {
  it('orders the owners from blocking input down to the default interactions', () => {
    expect(GESTURE_PRIORITY).toEqual([
      'blockingInput',
      'textEdit',
      'uiControl',
      'callback',
      'mode',
      'editHandle',
      'dataTipDrag',
      'default',
    ]);
  });
  it('gives the press to the first exclusive owner that claims it', () => {
    const asked: string[] = [];
    const claim = (name: string, takes: boolean) => () => {
      asked.push(name);
      return takes;
    };
    const result = claimGesture({
      default: claim('default', true),
      mode: claim('mode', true),
      textEdit: claim('textEdit', false),
      dataTipDrag: claim('dataTipDrag', true),
    });
    expect(result).toEqual({ owner: 'mode', shared: [] });
    // claims after the winner are not asked
    expect(asked).toEqual(['textEdit', 'mode']);
  });
  it('lets a callback share the press with the next owner', () => {
    const result = claimGesture({ callback: () => true, default: () => true });
    expect(result).toEqual({ owner: 'default', shared: ['callback'] });
  });
  it('reports no owner when nobody claims the press', () => {
    expect(claimGesture({ mode: () => false })).toEqual({ owner: null, shared: [] });
  });
  it('puts a blocking input before everything', () => {
    const result = claimGesture({
      uiControl: () => true,
      blockingInput: () => true,
      textEdit: () => true,
    });
    expect(result.owner).toBe('blockingInput');
  });
});
//=============================================================================
describe('interaction controller', () => {
  it('rests in idle, hover, mode, text edit or blocking input', () => {
    const c = createInteractionController();
    expect(c.snapshot().state).toBe('idle');
    c.hover(true);
    expect(c.snapshot().state).toBe('hover');
    c.setMode(true);
    expect(c.snapshot().state).toBe('mode');
    c.setTextEdit(true);
    expect(c.snapshot().state).toBe('textEdit');
    c.setBlockingInput(true);
    expect(c.snapshot().state).toBe('blockingInput');
    c.setBlockingInput(false);
    c.setTextEdit(false);
    c.setMode(false);
    c.hover(false);
    expect(c.snapshot().state).toBe('idle');
  });
  it('goes from pressed to dragging past the threshold, back to rest on release', () => {
    const changes: InteractionSnapshot[] = [];
    const c = createInteractionController((s) => changes.push(s));
    c.setMode(true);
    c.press('mode', 10, 10);
    expect(c.snapshot()).toEqual({ state: 'pressed', owner: 'mode' });
    c.move(11, 11);
    expect(c.snapshot().state).toBe('pressed');
    c.move(14, 10);
    expect(c.snapshot()).toEqual({ state: 'dragging', owner: 'mode' });
    c.release();
    expect(c.snapshot()).toEqual({ state: 'mode', owner: null });
    expect(changes.map((s) => s.state)).toEqual(['mode', 'pressed', 'dragging', 'mode']);
  });
  it('keeps the rest state while a gesture runs', () => {
    const c = createInteractionController();
    c.press('default', 0, 0);
    c.hover(true);
    expect(c.snapshot().state).toBe('pressed');
    c.release();
    expect(c.snapshot().state).toBe('hover');
  });
  it('cancels the running gesture once, through cancelled', () => {
    const changes: string[] = [];
    const c = createInteractionController((s) => changes.push(s.state));
    const cancel = vi.fn();
    c.press('default', 0, 0, cancel);
    c.move(20, 0);
    expect(c.cancel('escape')).toBe(true);
    expect(cancel).toHaveBeenCalledTimes(1);
    expect(c.lastCancelReason()).toBe('escape');
    expect(c.snapshot()).toEqual({ state: 'idle', owner: null });
    expect(changes).toEqual(['pressed', 'dragging', 'cancelled', 'idle']);
    // nothing left to cancel
    expect(c.cancel('blur')).toBe(false);
    expect(cancel).toHaveBeenCalledTimes(1);
  });
  it('does not cancel a gesture already released', () => {
    const c = createInteractionController();
    const cancel = vi.fn();
    c.press('dataTipDrag', 0, 0, cancel);
    c.release();
    expect(c.cancel('pointercancel')).toBe(false);
    expect(cancel).not.toHaveBeenCalled();
  });
});
//=============================================================================
