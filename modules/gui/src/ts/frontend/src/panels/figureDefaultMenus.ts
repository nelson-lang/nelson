//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { FigureTool } from '../rpc/figureTypes';
import type { MenuNode } from '../rpc/types';
import { t } from '../i18n';
import type { AnnotationItem } from './insertGalleryModel';
import { figureExportSaveLabel } from './useFigureExport';
//=============================================================================
// The menus a figure with MenuBar 'figure' shows before the menus of the user: File,
// Edit, View, Insert and Tools, each item running an action the figure window already
// has. Their handles are negative, apart from the handles of the engine.
//=============================================================================
export interface DefaultMenuActions {
  saveAs: () => void;
  exportPng: () => void;
  print: () => void;
  close: () => void;
  undo: () => void;
  redo: () => void;
  canUndo: boolean;
  canRedo: boolean;
  copyFigure: () => void;
  properties: () => void;
  detailsVisible: boolean;
  toggleDetails: () => void;
  insert: (item: string) => void;
  annotate: (item: AnnotationItem) => void;
  tool: FigureTool;
  zoomOut: boolean;
  setTool: (tool: FigureTool) => void;
  action: (request: Record<string, unknown>) => void;
}
//=============================================================================
export interface DefaultMenus {
  menus: MenuNode[];
  // runs the item of a handle; false for a handle of the engine
  run: (handle: number) => boolean;
}
//=============================================================================
interface Entry {
  text: string;
  run?: () => void;
  checked?: boolean;
  disabled?: boolean;
  separator?: boolean;
  children?: Entry[];
}
//=============================================================================
function entries(a: DefaultMenuActions): Entry[] {
  const mode =
    (tool: FigureTool, zoomOut = false): Entry['run'] =>
    () => {
      if (zoomOut)
        a.action({ action: 'mode', mode: a.tool === 'zoom' && a.zoomOut ? 'inspect' : 'zoomout' });
      else a.setTool(a.tool === tool && !a.zoomOut ? 'inspect' : tool);
    };
  const toolEntry = (text: string, tool: FigureTool, zoomOut = false): Entry => ({
    text,
    run: mode(tool, zoomOut),
    checked: a.tool === tool && (tool !== 'zoom' || a.zoomOut === zoomOut),
  });
  const annotation = (text: string, item: AnnotationItem, separator = false): Entry => ({
    text,
    run: () => a.annotate(item),
    separator,
  });
  return [
    {
      text: t('File'),
      children: [
        { text: t('Save as…'), run: a.saveAs },
        { text: figureExportSaveLabel('png'), run: a.exportPng },
        { text: t('Print…'), run: a.print, separator: true },
        { text: t('Close'), run: a.close, separator: true },
      ],
    },
    {
      text: t('Edit'),
      children: [
        { text: t('Undo'), run: a.undo, disabled: !a.canUndo },
        { text: t('Redo'), run: a.redo, disabled: !a.canRedo },
        { text: t('Copy figure'), run: a.copyFigure, separator: true },
        { text: t('Figure properties'), run: a.properties, separator: true },
      ],
    },
    {
      text: t('View'),
      children: [{ text: t('Plot details bar'), run: a.toggleDetails, checked: a.detailsVisible }],
    },
    {
      text: t('Insert'),
      children: [
        { text: t('X label'), run: () => a.insert('xlabel') },
        { text: t('Y label'), run: () => a.insert('ylabel') },
        { text: t('Title'), run: () => a.insert('title') },
        { text: t('Legend'), run: () => a.insert('legend') },
        { text: t('Colorbar'), run: () => a.insert('colorbar') },
        annotation(t('Line'), 'line', true),
        annotation(t('Arrow'), 'arrow'),
        annotation(t('Text arrow'), 'textarrow'),
        annotation(t('Double arrow'), 'doublearrow'),
        annotation(t('Text box'), 'textbox'),
        annotation(t('Rectangle'), 'rectangle'),
        annotation(t('Ellipse'), 'ellipse'),
      ],
    },
    {
      text: t('Tools'),
      children: [
        toolEntry(t('Edit Plot'), 'edit'),
        { ...toolEntry(t('Zoom in'), 'zoom'), separator: true },
        toolEntry(t('Zoom out'), 'zoom', true),
        toolEntry(t('&Pan'), 'pan'),
        toolEntry(t('&Rotate'), 'rotate'),
        // the inspection a figure starts with: it reads the data under the pointer
        { text: t('Data tips'), run: () => a.setTool('inspect') },
        toolEntry(t('&Brush'), 'brush'),
        { text: t('Restore view'), run: () => a.action({ action: 'restore' }), separator: true },
        { text: t('Fit'), run: () => a.action({ action: 'fit' }) },
      ],
    },
  ];
}
//=============================================================================
export function figureDefaultMenus(actions: DefaultMenuActions): DefaultMenus {
  const runs = new Map<number, () => void>();
  let next = -1;
  const node = (entry: Entry): MenuNode => {
    const handle = next--;
    if (entry.run) runs.set(handle, entry.run);
    const result: MenuNode = { handle, text: entry.text };
    if (entry.separator) result.separator = true;
    if (entry.checked) result.checked = true;
    if (entry.disabled) result.disabled = true;
    if (entry.children) result.children = entry.children.map(node);
    return result;
  };
  const menus = entries(actions).map(node);
  return {
    menus,
    run: (handle) => {
      const run = runs.get(handle);
      if (!run) return false;
      run();
      return true;
    },
  };
}
//=============================================================================
// The text of a menu as shown: '&' marks the mnemonic letter and '&&' is an '&'.
export function menuDisplayText(text: string): string {
  return text.replace(/&(&?)/g, (_, double: string) => (double ? '&' : ''));
}
//=============================================================================
// The item a Ctrl+key (Cmd+key) runs: the first enabled item of the menu bar, without
// submenu, whose Accelerator is that key; null for another key.
export function menuAcceleratorTarget(
  menus: MenuNode[] | undefined,
  event: { key: string; ctrlKey: boolean; metaKey: boolean; altKey: boolean; shiftKey: boolean }
): number | null {
  if (!menus || !(event.ctrlKey || event.metaKey) || event.altKey || event.shiftKey) return null;
  if (event.key.length !== 1) return null;
  const key = event.key.toLowerCase();
  const find = (items: MenuNode[]): number | null => {
    for (const item of items) {
      if (item.disabled) continue;
      if (item.children && item.children.length > 0) {
        const found = find(item.children);
        if (found !== null) return found;
      } else if (item.accelerator && item.accelerator.toLowerCase() === key) {
        return item.handle;
      }
    }
    return null;
  };
  return find(menus);
}
//=============================================================================
// The shortcut shown at the right of an item.
export function acceleratorLabel(accelerator: string | undefined, mac: boolean): string {
  if (!accelerator) return '';
  return `${mac ? '⌘' : 'Ctrl+'}${accelerator.toUpperCase()}`;
}
//=============================================================================
