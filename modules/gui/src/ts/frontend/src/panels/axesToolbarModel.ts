//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { DesktopIconName } from '../components/DesktopIcon';
import type { FigureTool } from '../rpc/figureTypes';
import type { AxesToolbarEntry, RotatableAxes } from '../rpc/types';
//=============================================================================
// The toolbar of an axes: shown over the top right corner of the axes while the
// pointer is on the axes or on the toolbar, and only then.
//=============================================================================
export type AxesToolbarButton =
  | 'export'
  | 'brush'
  | 'datacursor'
  | 'rotate'
  | 'pan'
  | 'zoomin'
  | 'zoomout'
  | 'restoreview';
//=============================================================================
export const DEFAULT_AXES_TOOLBAR: AxesToolbarButton[] = [
  'export',
  'brush',
  'datacursor',
  'rotate',
  'pan',
  'zoomin',
  'zoomout',
  'restoreview',
];
//=============================================================================
// The mode a state button turns on; push buttons have none.
export const AXES_TOOLBAR_MODES: Partial<Record<AxesToolbarButton, FigureTool>> = {
  brush: 'brush',
  datacursor: 'inspect',
  rotate: 'rotate',
  pan: 'pan',
  zoomin: 'zoom',
};
//=============================================================================
// The icon the page draws for an icon name of the axes toolbar.
export const AXES_TOOLBAR_ICONS: Record<AxesToolbarButton, DesktopIconName> = {
  export: 'export',
  brush: 'brush',
  datacursor: 'datatip',
  rotate: 'rotate',
  pan: 'pan',
  zoomin: 'zoom',
  zoomout: 'zoomout',
  restoreview: 'home',
};
export function isAxesToolbarButton(name: string | undefined): name is AxesToolbarButton {
  return name !== undefined && (DEFAULT_AXES_TOOLBAR as string[]).includes(name);
}
//=============================================================================
// A button shown on an axes: a mode or action of the figure window (builtin), a
// button object of the engine (entry), or a button object that runs a mode.
export interface AxesToolbarItem {
  key: string;
  builtin?: AxesToolbarButton;
  entry?: AxesToolbarEntry;
}
//=============================================================================
// The buttons shown on an axes, from left to right: none when its toolbar is off,
// the default set or the buttons of its toolbar; rotation only on a 3D axes.
export function axesToolbarButtons(axis: RotatableAxes): AxesToolbarItem[] {
  const toolbar = axis.toolbar;
  if (toolbar === false) return [];
  const shown = (button: AxesToolbarButton) => button !== 'rotate' || !!axis.is3d;
  if (!Array.isArray(toolbar)) {
    return DEFAULT_AXES_TOOLBAR.filter(shown).map((button) => ({ key: button, builtin: button }));
  }
  const items: AxesToolbarItem[] = [];
  for (const entry of toolbar) {
    const builtin = isAxesToolbarButton(entry.builtin) ? entry.builtin : undefined;
    if (builtin && !shown(builtin)) continue;
    items.push({ key: String(entry.handle), builtin, entry });
  }
  return items;
}
//=============================================================================
//=============================================================================
// Above the top right corner of the axes when the figure leaves room for it there,
// otherwise inside that corner.
export function axesToolbarInside(axis: RotatableAxes, figureHeight: number): boolean {
  return axis.rect[1] * figureHeight < AXES_TOOLBAR_HEIGHT + 2;
}
export const AXES_TOOLBAR_HEIGHT = 26;
//=============================================================================
// The engine request of a push button, or the tool a state button selects (a
// pressed mode goes back to the default inspection). Zoom out is the zoom mode
// with its direction out: the engine takes it as the mode 'zoomout'.
export function axesToolbarPress(
  button: AxesToolbarButton,
  axesHandle: number,
  tool: FigureTool,
  zoomOut = false
): { request: Record<string, unknown> } | { tool: FigureTool } | null {
  if (button === 'restoreview') return { request: { action: 'restore', axesHandle } };
  if (button === 'zoomout') {
    return tool === 'zoom' && zoomOut
      ? { tool: 'inspect' }
      : { request: { action: 'mode', mode: 'zoomout' } };
  }
  const mode = AXES_TOOLBAR_MODES[button];
  if (!mode) return null;
  if (button === 'zoomin' && zoomOut) return { tool: 'zoom' };
  return { tool: tool === mode ? 'inspect' : mode };
}
//=============================================================================
// Whether a mode button shows pressed: zoom in and zoom out share the zoom mode.
export function axesToolbarPressed(
  button: AxesToolbarButton,
  tool: FigureTool,
  zoomOut: boolean
): boolean | undefined {
  if (button === 'zoomout') return tool === 'zoom' && zoomOut;
  const mode = AXES_TOOLBAR_MODES[button];
  if (!mode) return undefined;
  return tool === mode && (button !== 'zoomin' || !zoomOut);
}
//=============================================================================
// The tooltips the engine gives the buttons of axtoolbar: the page shows its own
// words for them, and a tooltip the user set as it is.
export const AXES_TOOLBAR_TOOLTIPS: Record<AxesToolbarButton, string> = {
  export: 'Export',
  brush: 'Brush data',
  datacursor: 'Data tips',
  rotate: 'Rotate 3D',
  pan: 'Pan',
  zoomin: 'Zoom in',
  zoomout: 'Zoom out',
  restoreview: 'Restore view',
};
//=============================================================================
