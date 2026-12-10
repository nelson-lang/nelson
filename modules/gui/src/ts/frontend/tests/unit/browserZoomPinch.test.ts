//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { afterEach, expect, it, vi } from 'vitest';
import {
  FIGURE_STAGE_ATTRIBUTE,
  FONT_ZOOM_EVENT,
  installBrowserZoomLock,
} from '../../src/desktop/browserZoom';
//=============================================================================
let uninstall: (() => void) | undefined;
afterEach(() => {
  uninstall?.();
  document.body.innerHTML = '';
});
//=============================================================================
it('lets a trackpad pinch over a figure reach the figure, and zooms the page elsewhere', () => {
  uninstall = installBrowserZoomLock(window);
  const stage = document.createElement('div');
  stage.setAttribute(FIGURE_STAGE_ATTRIBUTE, '');
  const canvas = document.createElement('canvas');
  stage.append(canvas);
  const editor = document.createElement('div');
  document.body.append(stage, editor);
  const fontZoom = vi.fn();
  window.addEventListener(FONT_ZOOM_EVENT, fontZoom);
  const reached = vi.fn();
  canvas.addEventListener('wheel', reached);
  const pinch = new WheelEvent('wheel', {
    deltaY: -4,
    ctrlKey: true,
    bubbles: true,
    cancelable: true,
  });
  canvas.dispatchEvent(pinch);
  // no page zoom, the browser zoom blocked, the figure reached
  expect(pinch.defaultPrevented).toBe(true);
  expect(reached).toHaveBeenCalledTimes(1);
  expect(fontZoom).not.toHaveBeenCalled();
  const elsewhere = new WheelEvent('wheel', {
    deltaY: -4,
    ctrlKey: true,
    bubbles: true,
    cancelable: true,
  });
  editor.dispatchEvent(elsewhere);
  expect(fontZoom).toHaveBeenCalledTimes(1);
  window.removeEventListener(FONT_ZOOM_EVENT, fontZoom);
});
//=============================================================================
