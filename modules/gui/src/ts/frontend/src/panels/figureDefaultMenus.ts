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
// Edit, View, Insert and Tools. The engine holds them as hidden uimenu objects and
// sends their tree; each item is known here by its Tag. An item the engine runs, or
// one the user gave a MenuSelectedFcn, goes back to the engine; the window runs the
// others. Without a tree from the engine, the handles are negative.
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
  figureToolbar?: boolean;
}
//=============================================================================
export interface DefaultMenus {
  menus: MenuNode[];
  // runs the item of a handle; false for a handle the engine runs
  run: (handle: number) => boolean;
}
//=============================================================================
interface Entry {
  tag: string;
  // the Text the engine gives the item: another text is the user's, shown as is
  english: string;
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
  const toolEntry = (
    tag: string,
    english: string,
    text: string,
    tool: FigureTool,
    zoomOut = false
  ): Entry => ({
    tag,
    english,
    text,
    run: mode(tool, zoomOut),
    checked: a.tool === tool && (tool !== 'zoom' || a.zoomOut === zoomOut),
  });
  const insert = (tag: string, english: string, text: string, item: string): Entry => ({
    tag,
    english,
    text,
    run: () => a.insert(item),
  });
  const annotation = (
    tag: string,
    english: string,
    text: string,
    item: AnnotationItem,
    separator = false
  ): Entry => ({ tag, english, text, run: () => a.annotate(item), separator });
  // the items the engine runs carry no run
  const engine = (tag: string, english: string, text: string, separator = false): Entry => ({
    tag,
    english,
    text,
    separator,
  });
  return [
    {
      tag: 'figMenuFile',
      english: '&File',
      text: t('File'),
      children: [
        engine('figMenuNewFigure', 'New Figure', t('New figure')),
        engine('figMenuOpen', '&Open...', t('Open…')),
        { tag: 'figMenuFileClose', english: '&Close', text: t('Close'), run: a.close },
        engine('figMenuFileSave', '&Save', t('Save'), true),
        { tag: 'figMenuFileSaveAs', english: 'Save &As...', text: t('Save as…'), run: a.saveAs },
        {
          tag: 'figMenuFileExportPng',
          english: 'Export &PNG...',
          text: figureExportSaveLabel('png'),
          run: a.exportPng,
        },
        {
          tag: 'printMenu',
          english: '&Print...',
          text: t('Print…'),
          run: a.print,
          separator: true,
        },
      ],
    },
    {
      tag: 'figMenuEdit',
      english: '&Edit',
      text: t('Edit'),
      children: [
        {
          tag: 'figMenuEditUndo',
          english: '&Undo',
          text: t('Undo'),
          run: a.undo,
          disabled: !a.canUndo,
        },
        {
          tag: 'figMenuEditRedo',
          english: '&Redo',
          text: t('Redo'),
          run: a.redo,
          disabled: !a.canRedo,
        },
        {
          tag: 'figMenuEditCopyFigure',
          english: 'Copy &Figure',
          text: t('Copy figure'),
          run: a.copyFigure,
          separator: true,
        },
        {
          tag: 'figMenuEditGCF',
          english: 'F&igure Properties...',
          text: t('Figure properties'),
          run: a.properties,
          separator: true,
        },
        engine('figMenuEditGCA', '&Axes Properties...', t('Axes properties…')),
        engine('figMenuEditGCO', 'Current Ob&ject Properties...', t('Current object properties…')),
      ],
    },
    {
      tag: 'figMenuView',
      english: '&View',
      text: t('View'),
      children: [
        {
          ...engine('figMenuFigureToolbar', '&Figure Toolbar', t('Figure toolbar')),
          checked: a.figureToolbar,
        },
        engine('figMenuCameraToolbar', '&Camera Toolbar', t('Camera toolbar')),
        {
          tag: 'figMenuPlotDetails',
          english: 'Plot &Details Bar',
          text: t('Plot details bar'),
          run: a.toggleDetails,
          checked: a.detailsVisible,
        },
        engine('figMenuPropertyInspector', 'Property Inspector', t('Property inspector'), true),
      ],
    },
    {
      tag: 'figMenuInsert',
      english: '&Insert',
      text: t('Insert'),
      children: [
        insert('figMenuInsertXLabel', '&X Label', t('X label'), 'xlabel'),
        insert('figMenuInsertYLabel', '&Y Label', t('Y label'), 'ylabel'),
        insert('figMenuInsertTitle', '&Title', t('Title'), 'title'),
        { ...insert('figMenuInsertLegend', '&Legend', t('Legend'), 'legend'), separator: true },
        insert('figMenuInsertColorbar', '&Colorbar', t('Colorbar'), 'colorbar'),
        annotation('figMenuInsertLine', 'Li&ne', t('Line'), 'line', true),
        annotation('figMenuInsertArrow', 'A&rrow', t('Arrow'), 'arrow'),
        annotation('figMenuInsertTextArrow', 'T&ext Arrow', t('Text arrow'), 'textarrow'),
        annotation('figMenuInsertArrow2', 'Dou&ble Arrow', t('Double arrow'), 'doublearrow'),
        annotation('figMenuInsertTextbox', 'TextB&ox', t('Text box'), 'textbox'),
        annotation('figMenuInsertRectangle', 'Rectan&gle', t('Rectangle'), 'rectangle'),
        annotation('figMenuInsertEllipse', 'Elli&pse', t('Ellipse'), 'ellipse'),
      ],
    },
    {
      tag: 'figMenuTools',
      english: '&Tools',
      text: t('Tools'),
      children: [
        toolEntry('figMenuToolsPlotedit', '&Edit Plot', t('Edit Plot'), 'edit'),
        { ...toolEntry('figMenuZoomIn', 'Zoom &In', t('Zoom in'), 'zoom'), separator: true },
        toolEntry('figMenuZoomOut', 'Zoom &Out', t('Zoom out'), 'zoom', true),
        toolEntry('figMenuPan', '&Pan', t('&Pan'), 'pan'),
        toolEntry('figMenuRotate3D', '&Rotate 3D', t('&Rotate'), 'rotate'),
        // the inspection a figure starts with: it reads the data under the pointer
        {
          tag: 'figMenuDatatip',
          english: '&Data Tips',
          text: t('Data tips'),
          run: () => a.setTool('inspect'),
        },
        toolEntry('figDataManagerBrushTools', 'B&rushing', t('&Brush'), 'brush'),
        engine('figLinked', '&Link', t('Link')),
        {
          tag: 'figMenuResetView',
          english: 'Reset &View',
          text: t('Restore view'),
          run: () => a.action({ action: 'restore' }),
          separator: true,
        },
        {
          tag: 'figMenuFit',
          english: '&Fit',
          text: t('Fit'),
          run: () => a.action({ action: 'fit' }),
        },
      ],
    },
    {
      tag: 'figMenuHelp',
      english: '&Help',
      text: t('Help'),
      children: [
        engine('figMenuHelpGraphics', '&Graphics Help', t('Graphics help')),
        engine('figMenuHelpAnnotatingGraphs', '&Annotating Graphs', t('Annotating graphs'), true),
        engine('figMenuHelpPrintingExport', 'Printing and &Exporting', t('Printing and exporting')),
      ],
    },
  ];
}
//=============================================================================
// The menus from the tree of the engine: its items in its order, with what the user
// changed in them (Text, Separator, Enable, Checked, Visible, MenuSelectedFcn).
function fromEngine(
  nodes: MenuNode[],
  known: Map<string, Entry>,
  runs: Map<number, () => void>
): MenuNode[] {
  return nodes.map((node) => {
    const entry = node.tag ? known.get(node.tag) : undefined;
    if (entry?.run && !node.hasCallback) runs.set(node.handle, entry.run);
    const result: MenuNode = {
      handle: node.handle,
      text: entry && node.text === entry.english ? entry.text : node.text,
    };
    if (node.separator) result.separator = true;
    if (node.checked || entry?.checked) result.checked = true;
    if (node.disabled || entry?.disabled) result.disabled = true;
    if (node.hasCallback) result.hasCallback = true;
    if (node.children && node.children.length > 0) {
      result.children = fromEngine(node.children, known, runs);
    }
    return result;
  });
}
//=============================================================================
export function figureDefaultMenus(
  actions: DefaultMenuActions,
  engineTree?: MenuNode[]
): DefaultMenus {
  const runs = new Map<number, () => void>();
  const list = entries(actions);
  let menus: MenuNode[];
  if (engineTree) {
    const known = new Map<string, Entry>();
    const index = (items: Entry[]) => {
      for (const item of items) {
        known.set(item.tag, item);
        if (item.children) index(item.children);
      }
    };
    index(list);
    menus = fromEngine(engineTree, known, runs);
  } else {
    // without the engine, only the items the window runs
    const ownItems = (items: Entry[]): Entry[] =>
      items
        .filter((item) => item.run || item.children)
        .map((item) => (item.children ? { ...item, children: ownItems(item.children) } : item))
        .filter((item) => !item.children || item.children.length > 0);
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
    menus = ownItems(list).map(node);
  }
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
