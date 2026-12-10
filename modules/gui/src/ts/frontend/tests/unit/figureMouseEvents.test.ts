//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, expect, it } from 'vitest';
import {
  createFigureMouseSender,
  createFigureScrollSender,
  figureMouseEventPayload,
  wheelNotches,
  MOTION_PROBE_INTERVAL_MS,
  resolveSelectionType,
  type FigureMouseEventPayload,
  type FigureMouseEventResult,
} from '../../src/panels/figureMouseEvents';
//=============================================================================
const box = { left: 100, top: 50, width: 400, height: 300 };
function deferred() {
  let resolve: (value: FigureMouseEventResult) => void = () => undefined;
  const promise = new Promise<FigureMouseEventResult>((r) => (resolve = r));
  return { promise, resolve };
}
//=============================================================================
const flush = () => new Promise((r) => setTimeout(r, 0));
describe('figure mouse events', () => {
  it('maps the client position to figure pixels with a bottom-left origin', () => {
    expect(
      figureMouseEventPayload(7, 'press', { clientX: 300, clientY: 110 }, box, 400, 300)
    ).toMatchObject({ handle: 7, action: 'press', x: 200, y: 240 });
  });

  it('undoes the CSS scale of the stage during a resize preview', () => {
    const scaled = { left: 0, top: 0, width: 200, height: 150 };
    expect(
      figureMouseEventPayload(7, 'motion', { clientX: 50, clientY: 150 }, scaled, 400, 300)
    ).toMatchObject({ handle: 7, action: 'motion', x: 100, y: 0 });
  });

  it('carries the gesture (button, modifiers, double click) for the SelectionType', () => {
    const payload = figureMouseEventPayload(
      7,
      'press',
      { clientX: 300, clientY: 110, button: 2, shiftKey: true, ctrlKey: false, detail: 2 },
      box,
      400,
      300
    );
    expect(payload).toMatchObject({ button: 2, shiftKey: true, ctrlKey: false, doubleClick: true });
  });

  it('makes left and right held together the middle button (extend)', () => {
    const chord = (action: 'press' | 'release') =>
      figureMouseEventPayload(
        1,
        action,
        { clientX: 0, clientY: 0, button: 2, buttons: 3 },
        box,
        400,
        300
      );
    expect(chord('press').button).toBe(1);
    expect(resolveSelectionType(chord('press').button, false, false, false)).toBe('extend');
    expect(chord('release').button).toBe(2);
  });

  it('takes Command on macOS as Control, and a pen tip as the left button', () => {
    const at = (event: Record<string, unknown>, isMac: boolean) =>
      figureMouseEventPayload(
        1,
        'press',
        { clientX: 0, clientY: 0, ...event },
        box,
        400,
        300,
        isMac
      );
    expect(at({ metaKey: true }, true).ctrlKey).toBe(true);
    expect(at({ metaKey: true }, false).ctrlKey).toBe(false);
    expect(at({ button: 1, pointerType: 'pen' }, false).button).toBe(0);
    expect(at({ button: 2, pointerType: 'pen' }, false).button).toBe(2);
  });

  it('resolves the SelectionType like the engine', () => {
    expect(resolveSelectionType(0, false, false, false)).toBe('normal');
    expect(resolveSelectionType(0, true, false, false)).toBe('extend');
    expect(resolveSelectionType(1, false, false, false)).toBe('extend');
    expect(resolveSelectionType(0, false, true, false)).toBe('alt');
    expect(resolveSelectionType(2, false, false, false)).toBe('alt');
    expect(resolveSelectionType(0, false, false, true)).toBe('open');
    // a double click wins over every modifier
    expect(resolveSelectionType(2, true, true, true)).toBe('open');
  });

  it('keeps one motion in flight and sends the latest position next', async () => {
    const sent: FigureMouseEventPayload[] = [];
    const pending = [deferred(), deferred()];
    const send = createFigureMouseSender((payload) => {
      sent.push(payload);
      return pending[sent.length - 1]?.promise ?? Promise.resolve({ ok: true, motion: true });
    });
    const motion = (x: number): FigureMouseEventPayload => ({
      handle: 1,
      action: 'motion',
      x,
      y: 0,
    });
    send(motion(1));
    send(motion(2));
    send(motion(3));
    expect(sent.map((p) => p.x)).toEqual([1]);
    pending[0].resolve({ ok: true, motion: true });
    await flush();
    expect(sent.map((p) => p.x)).toEqual([1, 3]);
  });

  it('stops sending motion when the figure does not listen, but always sends clicks', async () => {
    let clock = 0;
    const sent: FigureMouseEventPayload[] = [];
    const send = createFigureMouseSender(
      (payload) => {
        sent.push(payload);
        return Promise.resolve({ ok: true, motion: false });
      },
      () => clock
    );
    send({ handle: 1, action: 'press', x: 0, y: 0 });
    await flush();
    send({ handle: 1, action: 'motion', x: 1, y: 0 });
    send({ handle: 1, action: 'release', x: 2, y: 0 });
    expect(sent.map((p) => p.action)).toEqual(['press', 'motion', 'release']);
    await flush();
    send({ handle: 1, action: 'motion', x: 3, y: 0 });
    expect(sent).toHaveLength(3);
    clock += MOTION_PROBE_INTERVAL_MS;
    send({ handle: 1, action: 'motion', x: 4, y: 0 });
    expect(sent.map((p) => p.x)).toEqual([0, 1, 2, 4]);
  });

  it('never delivers a queued motion after the release that follows it', async () => {
    const pending = [deferred()];
    const sent: FigureMouseEventPayload[] = [];
    const send = createFigureMouseSender((payload) => {
      sent.push(payload);
      return pending[sent.length - 1]?.promise ?? Promise.resolve({ ok: true, motion: true });
    });
    send({ handle: 1, action: 'motion', x: 1, y: 0 });
    send({ handle: 1, action: 'motion', x: 2, y: 0 });
    send({ handle: 1, action: 'release', x: 3, y: 0 });
    pending[0].resolve({ ok: true, motion: true });
    await flush();
    expect(sent.map((p) => `${p.action}:${p.x}`)).toEqual(['motion:1', 'release:3']);
  });
});
//=============================================================================
describe('figure wheel events', () => {
  const base = { handle: 1, x: 10, y: 20 };
  it('counts notches in lines, pixels and pages', () => {
    expect(wheelNotches(3, 1)).toBe(1);
    expect(wheelNotches(-100, 0)).toBe(-1);
    expect(wheelNotches(2, 2)).toBe(2);
  });
  it('adds fractions up to whole notches and keeps the remainder', async () => {
    const sent: FigureMouseEventPayload[] = [];
    const scroll = createFigureScrollSender(async (payload) => {
      sent.push(payload);
      return { ok: true };
    });
    scroll(base, 0.4, 0);
    scroll(base, 0.4, 0);
    expect(sent).toHaveLength(0);
    scroll(base, 0.4, 0);
    await Promise.resolve();
    expect(sent).toEqual([
      { ...base, action: 'scroll', verticalScrollCount: 1, horizontalScrollCount: 0 },
    ]);
  });
  it('sends the notches turned during a request together', async () => {
    const sent: FigureMouseEventPayload[] = [];
    let release: () => void = () => undefined;
    const scroll = createFigureScrollSender(
      (payload) =>
        new Promise<FigureMouseEventResult>((resolve) => {
          sent.push(payload);
          release = () => resolve({ ok: true });
        })
    );
    scroll(base, 1, 0);
    scroll(base, 1, 0);
    scroll(base, 1, 0);
    expect(sent).toHaveLength(1);
    release();
    await new Promise((resolve) => setTimeout(resolve, 0));
    expect(sent.map((p) => p.verticalScrollCount)).toEqual([1, 2]);
  });
  it('starts again from zero when the direction changes', async () => {
    const sent: FigureMouseEventPayload[] = [];
    const scroll = createFigureScrollSender(async (payload) => {
      sent.push(payload);
      return { ok: true };
    });
    scroll(base, 0.6, 0);
    scroll(base, -1, 0);
    await Promise.resolve();
    expect(sent.map((p) => p.verticalScrollCount)).toEqual([-1]);
  });
});
//=============================================================================
