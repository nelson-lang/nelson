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
import { createRoot } from 'react-dom/client';
import { expect, it, vi } from 'vitest';
import type { ToolNode } from '../../src/rpc/types';
import { isDesktopIconName } from '../../src/components/DesktopIcon';
import { FigureToolbars } from '../../src/panels/FigureToolbars';
//=============================================================================
const CAMERA_ICONS = [
  'orbit',
  'orbitscenelight',
  'pan',
  'dollyhv',
  'dollyfb',
  'zoom',
  'roll',
  'x',
  'y',
  'z',
  'none',
  'scenelight',
  'orthographic',
  'perspective',
  'reset',
  'stop',
].map((name) => `camera-${name}`);
//=============================================================================
function tool(handle: number, extra: Partial<ToolNode>): ToolNode {
  return {
    handle,
    toggle: true,
    state: false,
    tooltip: `tool ${handle}`,
    enabled: true,
    separator: false,
    ...extra,
  };
}
//=============================================================================
it('knows every icon of the camera toolbar', () => {
  for (const name of CAMERA_ICONS) {
    expect(isDesktopIconName(name), name).toBe(true);
  }
  expect(isDesktopIconName('camera-unknown')).toBe(false);
  expect(isDesktopIconName(undefined)).toBe(false);
});
//=============================================================================
it('draws the camera icons by the page and the other tools from their pixels', () => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  const onSelect = vi.fn();
  const tools = [
    tool(1, { iconName: 'camera-orbit', state: true }),
    tool(2, { iconName: 'camera-unknown', iconUrl: 'data:image/png;base64,AA==' }),
    tool(3, { iconName: 'settings', iconUrl: 'data:image/png;base64,AA==' }),
  ];
  act(() => root.render(<FigureToolbars toolbars={[{ handle: 10, tools }]} onSelect={onSelect} />));
  const buttons = [...host.querySelectorAll('button')];
  expect(buttons).toHaveLength(3);
  // a camera icon is a vector drawing of the page, never a bitmap
  expect(buttons[0].querySelector('.desktop-icon')).not.toBeNull();
  expect(buttons[0].querySelector('img')).toBeNull();
  // an unknown camera name, or a name outside the camera set, keeps its pixels
  expect(buttons[1].querySelector('.desktop-icon')).toBeNull();
  expect(buttons[1].querySelector('img')).not.toBeNull();
  expect(buttons[2].querySelector('.desktop-icon')).toBeNull();
  act(() => buttons[0].click());
  expect(onSelect).toHaveBeenCalledWith(1);
  act(() => root.unmount());
  host.remove();
});
//=============================================================================
