//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { expect, it } from 'vitest';
import {
  menuNodes,
  modeMenuItems,
  modeMenuRequest,
  MODE_MENU_ZOOM_OUT,
} from '../../src/panels/figureModeMenu';
//=============================================================================
const label = (key: string) => key;
//=============================================================================
it('lists the zoom menu with the motion of the mode checked', () => {
  const items = modeMenuItems('zoom', 'horizontal', label);
  expect(items.map((item) => item.text)).toEqual(['Zoom out', 'Restore view', 'Zoom Options']);
  const options = items[2].children ?? [];
  expect(options.map((item) => item.text)).toEqual([
    'Unconstrained Zoom',
    'Horizontal Zoom',
    'Vertical Zoom',
  ]);
  expect(options.map((item) => !!item.checked)).toEqual([false, true, false]);
});
//=============================================================================
it('lists the pan and rotation menus', () => {
  expect(modeMenuItems('pan', 'both', label).map((item) => item.text)).toEqual([
    'Restore view',
    'Pan Options',
  ]);
  expect(modeMenuItems('rotate', 'both', label).map((item) => item.text)).toEqual([
    'Restore view',
    'Go to X-Y view',
    'Go to X-Z view',
    'Go to Y-Z view',
  ]);
});
//=============================================================================
it('maps the entries to engine requests', () => {
  expect(modeMenuRequest('zoom', MODE_MENU_ZOOM_OUT, 7, [0.25, 0.75])).toEqual({
    action: 'zoom',
    axesHandle: 7,
    factor: 0.5,
    focusXFrac: 0.25,
    focusYFrac: 0.75,
  });
  const zoom = modeMenuItems('zoom', 'both', label);
  expect(modeMenuRequest('zoom', zoom[1].handle, 7, [0, 0])).toEqual({
    action: 'restore',
    axesHandle: 7,
  });
  const vertical = (zoom[2].children ?? [])[2];
  expect(modeMenuRequest('zoom', vertical.handle, 7, [0, 0])).toEqual({
    action: 'modemotion',
    mode: 'zoom',
    axesHandle: 7,
    motion: 'vertical',
  });
  const rotate = modeMenuItems('rotate', 'both', label);
  expect(modeMenuRequest('rotate', rotate[2].handle, 7, [0, 0])).toEqual({
    action: 'view',
    axesHandle: 7,
    azimuth: 0,
    elevation: 0,
  });
  expect(modeMenuRequest('pan', 999, 7, [0, 0])).toBeNull();
});
//=============================================================================
it('reads a single menu entry the engine gives as an object', () => {
  expect(menuNodes({ handle: 1, text: 'A', children: { handle: 2, text: 'B' } as never })).toEqual([
    { handle: 1, text: 'A', children: [{ handle: 2, text: 'B' }] },
  ]);
  expect(menuNodes(undefined)).toEqual([]);
});
//=============================================================================
