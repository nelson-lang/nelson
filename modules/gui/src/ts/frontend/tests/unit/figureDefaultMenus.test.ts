//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { expect, it, vi } from 'vitest';
import {
  acceleratorLabel,
  figureDefaultMenus,
  menuAcceleratorTarget,
  menuDisplayText,
  type DefaultMenuActions,
} from '../../src/panels/figureDefaultMenus';
import type { MenuNode } from '../../src/rpc/types';
//=============================================================================
function actions(more: Partial<DefaultMenuActions> = {}): DefaultMenuActions {
  return {
    saveAs: vi.fn(),
    exportPng: vi.fn(),
    print: vi.fn(),
    close: vi.fn(),
    undo: vi.fn(),
    redo: vi.fn(),
    canUndo: true,
    canRedo: false,
    copyFigure: vi.fn(),
    properties: vi.fn(),
    detailsVisible: false,
    toggleDetails: vi.fn(),
    insert: vi.fn(),
    annotate: vi.fn(),
    tool: 'inspect',
    zoomOut: false,
    setTool: vi.fn(),
    action: vi.fn(),
    ...more,
  };
}
// an item found by its text as shown
const item = (menus: MenuNode[], top: string, text: string) =>
  menus
    .find((menu) => menu.text === top)!
    .children!.find((child) => menuDisplayText(child.text).startsWith(text))!;
//=============================================================================
it('lists File, Edit, View, Insert and Tools with negative handles', () => {
  const { menus } = figureDefaultMenus(actions());
  expect(menus.map((menu) => menu.text)).toEqual(['File', 'Edit', 'View', 'Insert', 'Tools']);
  const handles: number[] = [];
  const walk = (nodes: MenuNode[]) =>
    nodes.forEach((node) => {
      handles.push(node.handle);
      if (node.children) walk(node.children);
    });
  walk(menus);
  expect(handles.every((handle) => handle < 0)).toBe(true);
  expect(new Set(handles).size).toBe(handles.length);
  expect(item(menus, 'Edit', 'Redo').disabled).toBe(true);
  expect(item(menus, 'Edit', 'Undo').disabled).toBeUndefined();
});
//=============================================================================
it('runs the actions of the figure window', () => {
  const a = actions({ tool: 'pan' });
  const { menus, run } = figureDefaultMenus(a);
  expect(run(item(menus, 'Edit', 'Copy figure').handle)).toBe(true);
  expect(a.copyFigure).toHaveBeenCalled();
  run(item(menus, 'Insert', 'Legend').handle);
  expect(a.insert).toHaveBeenCalledWith('legend');
  run(item(menus, 'Insert', 'Text arrow').handle);
  expect(a.annotate).toHaveBeenCalledWith('textarrow');
  // the mode on is checked, a second choice ends it
  expect(item(menus, 'Tools', 'Pan').checked).toBe(true);
  run(item(menus, 'Tools', 'Pan').handle);
  expect(a.setTool).toHaveBeenLastCalledWith('inspect');
  run(item(menus, 'Tools', 'Zoom out').handle);
  expect(a.action).toHaveBeenLastCalledWith({ action: 'mode', mode: 'zoomout' });
  run(item(menus, 'Tools', 'Restore view').handle);
  expect(a.action).toHaveBeenLastCalledWith({ action: 'restore' });
  // a handle of the engine is not one of them
  expect(run(42)).toBe(false);
});
//=============================================================================
it('shows zoom out checked in the zoom mode turned outward', () => {
  const { menus } = figureDefaultMenus(actions({ tool: 'zoom', zoomOut: true }));
  expect(item(menus, 'Tools', 'Zoom out').checked).toBe(true);
  expect(item(menus, 'Tools', 'Zoom in').checked).toBeUndefined();
});
//=============================================================================
it('reads the mnemonic marks of a menu text', () => {
  expect(menuDisplayText('&File')).toBe('File');
  expect(menuDisplayText('Save &As...')).toBe('Save As...');
  expect(menuDisplayText('Fish && Chips')).toBe('Fish & Chips');
});
//=============================================================================
it('finds the item of a Ctrl+key accelerator', () => {
  const menus: MenuNode[] = [
    {
      handle: 1,
      text: 'Run',
      children: [
        { handle: 2, text: 'Off', accelerator: 'k', disabled: true },
        { handle: 3, text: 'Go', accelerator: 'K' },
        {
          handle: 4,
          text: 'Sub',
          accelerator: 'g',
          children: [{ handle: 5, text: 'Deep', accelerator: 'g' }],
        },
      ],
    },
  ];
  const key = (k: string, more: Partial<KeyboardEvent> = {}) => ({
    key: k,
    ctrlKey: true,
    metaKey: false,
    altKey: false,
    shiftKey: false,
    ...more,
  });
  expect(menuAcceleratorTarget(menus, key('k'))).toBe(3);
  expect(menuAcceleratorTarget(menus, key('g'))).toBe(5);
  expect(menuAcceleratorTarget(menus, key('k', { ctrlKey: false }))).toBeNull();
  expect(menuAcceleratorTarget(menus, key('k', { ctrlKey: false, metaKey: true }))).toBe(3);
  expect(menuAcceleratorTarget(menus, key('k', { shiftKey: true }))).toBeNull();
  expect(menuAcceleratorTarget(menus, key('x'))).toBeNull();
  expect(menuAcceleratorTarget(undefined, key('k'))).toBeNull();
  expect(acceleratorLabel('k', false)).toBe('Ctrl+K');
  expect(acceleratorLabel('k', true)).toBe('⌘K');
  expect(acceleratorLabel('', false)).toBe('');
});
//=============================================================================
//=============================================================================
it('builds the menus from the uimenu objects of the engine', () => {
  const a = actions({ tool: 'pan' });
  const tree: MenuNode[] = [
    {
      handle: 10,
      tag: 'figMenuFile',
      text: '&File',
      children: [
        { handle: 11, tag: 'figMenuNewFigure', text: 'New Figure', hasCallback: true },
        { handle: 12, tag: 'figMenuFileSaveAs', text: 'Save &As...' },
        { handle: 13, tag: 'printMenu', text: 'My print', separator: true, disabled: true },
      ],
    },
    {
      handle: 20,
      tag: 'figMenuTools',
      text: '&Tools',
      children: [
        { handle: 21, tag: 'figMenuPan', text: '&Pan' },
        { handle: 22, tag: 'figMenuFit', text: '&Fit', hasCallback: true },
      ],
    },
  ];
  const { menus, run } = figureDefaultMenus(a, tree);
  // the handles of the engine, its order, the window's labels for unchanged texts
  expect(menus.map((menu) => menu.text)).toEqual(['File', 'Tools']);
  expect(menus[0].children!.map((child) => child.handle)).toEqual([11, 12, 13]);
  expect(menus[0].children![1].text).toBe('Save as…');
  // a text the user changed is shown as is, with its Enable and Separator
  expect(menus[0].children![2]).toMatchObject({
    text: 'My print',
    disabled: true,
    separator: true,
  });
  // the window runs its items; an engine item or one with a MenuSelectedFcn goes back
  expect(run(12)).toBe(true);
  expect(a.saveAs).toHaveBeenCalled();
  expect(run(11)).toBe(false);
  expect(run(22)).toBe(false);
  expect(a.action).not.toHaveBeenCalled();
  expect(menus[1].children![0].checked).toBe(true);
});
//=============================================================================
it('leaves out the engine items when the engine sends no tree', () => {
  const { menus } = figureDefaultMenus(actions());
  const file = menus.find((menu) => menu.text === 'File')!;
  expect(file.children!.some((child) => child.text === 'New figure')).toBe(false);
});
