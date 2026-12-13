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
  figureMenuBarMenus,
  liveMenuActions,
  menuAccelerators,
  menuAcceleratorTarget,
  menuBarAcceleratorTarget,
  menuDisplayText,
  menuRunGuard,
  type DefaultMenuActions,
} from '../../src/panels/figureDefaultMenus';
import { figureNativeMenuDescriptor } from '../../src/panels/figureNativeMenu';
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
// a Ctrl+key press
const ctrl = (k: string, more: Record<string, unknown> = {}) => ({
  key: k,
  ctrlKey: true,
  metaKey: false,
  altKey: false,
  shiftKey: false,
  preventDefault: vi.fn(),
  ...more,
});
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
//=============================================================================
it('shows the default menus alone, then before the menus of the user', () => {
  const defaults: MenuNode[] = [{ handle: 1, text: 'File' }];
  const user: MenuNode[] = [{ handle: 2, text: 'Run' }];
  expect(figureMenuBarMenus(defaults, undefined, false)).toEqual(defaults);
  expect(figureMenuBarMenus(defaults, user, false)).toEqual([...defaults, ...user]);
  // MenuBar 'none': the menus of the user alone, or no bar
  expect(figureMenuBarMenus(undefined, user, false)).toEqual(user);
  expect(figureMenuBarMenus(undefined, undefined, false)).toEqual([]);
});
//=============================================================================
it('gives a figure inside a document a bar only for menus of the user', () => {
  const defaults: MenuNode[] = [{ handle: 1, text: 'File' }];
  const user: MenuNode[] = [{ handle: 2, text: 'Run' }];
  expect(figureMenuBarMenus(defaults, undefined, true)).toEqual([]);
  expect(figureMenuBarMenus(defaults, [], true)).toEqual([]);
  expect(figureMenuBarMenus(defaults, user, true)).toEqual([...defaults, ...user]);
});
it('runs the actions of now from menus built before', () => {
  const first = actions();
  const live = { current: first };
  const { menus, run } = figureDefaultMenus(liveMenuActions(live));
  const second = actions({ canUndo: false });
  live.current = second;
  expect(run(item(menus, 'File', 'Save as').handle)).toBe(true);
  expect(first.saveAs).not.toHaveBeenCalled();
  expect(second.saveAs).toHaveBeenCalled();
  expect(run(item(menus, 'Insert', 'Title').handle)).toBe(true);
  expect(second.insert).toHaveBeenCalledWith('title');
  // what the menus show stays the state they were built with
  expect(item(menus, 'Edit', 'Undo').disabled).toBeUndefined();
});
//=============================================================================
it('keeps the accelerators of the engine tree and shows them', () => {
  const tree: MenuNode[] = [
    {
      handle: 10,
      tag: 'figMenuFile',
      text: '&File',
      children: [
        { handle: 11, tag: 'figMenuOpen', text: '&Open...', accelerator: 'O', hasCallback: true },
        { handle: 12, tag: 'figMenuFileClose', text: '&Close', accelerator: 'W' },
        // the user took the accelerator of Save away and gave Save As one
        { handle: 13, tag: 'figMenuFileSave', text: '&Save', hasCallback: true },
        { handle: 14, tag: 'figMenuFileSaveAs', text: 'Save &As...', accelerator: 'E' },
      ],
    },
  ];
  const a = actions();
  const { menus, run } = figureDefaultMenus(a, tree);
  expect(menus[0].children!.map((child) => child.accelerator)).toEqual(['O', 'W', undefined, 'E']);
  expect(acceleratorLabel(menus[0].children![0].accelerator, false)).toBe('Ctrl+O');
  // the key finds the item; the window runs Close, the engine runs Open
  const close = menuAcceleratorTarget(menus, ctrl('w'));
  expect(close).toBe(12);
  expect(run(close!)).toBe(true);
  expect(a.close).toHaveBeenCalled();
  expect(menuAcceleratorTarget(menus, ctrl('o'))).toBe(11);
  expect(run(11)).toBe(false);
  expect(menuAcceleratorTarget(menus, ctrl('s'))).toBeNull();
  expect(menuAcceleratorTarget(menus, ctrl('e'))).toBe(14);
  // the menu bar of the system takes them as its shortcuts
  const native = figureNativeMenuDescriptor(menus).menus[1].items;
  expect(native.map((entry) => entry.shortcut)).toEqual(['cmd+o', 'cmd+w', undefined, 'cmd+e']);
});
//=============================================================================
it('gives the items of the window their accelerators without the engine', () => {
  const { menus } = figureDefaultMenus(actions({ tool: 'edit' }));
  const shortcut = (top: string, text: string) => item(menus, top, text).accelerator;
  expect(shortcut('File', 'Close')).toBe('W');
  expect(shortcut('File', 'Print')).toBe('P');
  expect(shortcut('Edit', 'Undo')).toBe('Z');
  expect(shortcut('Edit', 'Redo')).toBe('Y');
  expect(shortcut('Edit', 'Cut')).toBe('X');
  expect(shortcut('Edit', 'Copy')).toBe('C');
  expect(shortcut('Edit', 'Paste')).toBe('V');
  expect(shortcut('Edit', 'Select All')).toBe('A');
  expect(shortcut('Edit', 'Delete')).toBeUndefined();
});
//=============================================================================
it('cuts, copies, pastes, deletes and selects all in the plot edit mode only', () => {
  const idle = figureDefaultMenus(actions());
  for (const text of ['Cut', 'Copy', 'Paste', 'Delete', 'Select All']) {
    expect(item(idle.menus, 'Edit', text).disabled).toBe(true);
  }
  // a disabled item leaves its key to the page: Ctrl+C still copies a selected text
  expect(menuAcceleratorTarget(idle.menus, ctrl('c'))).toBeNull();
  expect(menuAcceleratorTarget(idle.menus, ctrl('a'))).toBeNull();
  const a = actions({ tool: 'edit' });
  const { menus, run } = figureDefaultMenus(a);
  const requests: Record<string, string> = {
    Cut: 'cut',
    Copy: 'copy',
    Paste: 'paste',
    Delete: 'delete',
    'Select All': 'selectall',
  };
  for (const [text, request] of Object.entries(requests)) {
    const entry = item(menus, 'Edit', text);
    expect(entry.disabled).toBeUndefined();
    expect(run(entry.handle)).toBe(true);
    expect(a.action).toHaveBeenLastCalledWith({ action: 'edit', item: request });
  }
  expect(run(menuAcceleratorTarget(menus, ctrl('x'))!)).toBe(true);
  expect(a.action).toHaveBeenLastCalledWith({ action: 'edit', item: 'cut' });
  // a line above Cut, Select All and Copy figure, as the reference draws them
  expect(item(menus, 'Edit', 'Cut').separator).toBe(true);
  expect(item(menus, 'Edit', 'Select All').separator).toBe(true);
  expect(item(menus, 'Edit', 'Copy figure').separator).toBe(true);
});
//=============================================================================
it('inserts on an axes: a z label and a light in 3-D, nothing without axes', () => {
  const onAxes = ['X label', 'Y label', 'Z label', 'Title', 'Legend', 'Colorbar', 'Light source'];
  const none = figureDefaultMenus(actions({ hasAxes: false }));
  for (const text of onAxes) expect(item(none.menus, 'Insert', text).disabled).toBe(true);
  expect(item(none.menus, 'Insert', 'Line').disabled).toBeUndefined();
  const flat = figureDefaultMenus(actions({ hasAxes: true, is3d: false }));
  expect(item(flat.menus, 'Insert', 'X label').disabled).toBeUndefined();
  expect(item(flat.menus, 'Insert', 'Z label').disabled).toBe(true);
  expect(item(flat.menus, 'Insert', 'Light source').disabled).toBe(true);
  const a = actions({ hasAxes: true, is3d: true });
  const { menus, run } = figureDefaultMenus(a);
  const names = menus.find((menu) => menu.text === 'Insert')!.children!.map((child) => child.text);
  expect(names.slice(0, 4)).toEqual(['X label', 'Y label', 'Z label', 'Title']);
  expect(names[names.length - 1]).toBe('Light source');
  expect(item(menus, 'Insert', 'Light source').separator).toBe(true);
  run(item(menus, 'Insert', 'Z label').handle);
  expect(a.insert).toHaveBeenLastCalledWith('zlabel');
  run(item(menus, 'Insert', 'Light source').handle);
  expect(a.insert).toHaveBeenLastCalledWith('light');
});
//=============================================================================
it('lists Tools and File in the order of the reference', () => {
  const tree = (items: [string, string][]): MenuNode[] =>
    items.map(([tag, text], index) => ({ handle: index + 1, tag, text }));
  const { menus } = figureDefaultMenus(actions());
  const tools = menus.find((menu) => menu.text === 'Tools')!.children!;
  expect(tools.map((child) => menuDisplayText(child.text))).toEqual([
    'Edit Plot',
    'Brush',
    'Zoom in',
    'Zoom out',
    'Pan',
    'Rotate',
    'Data tips',
    'Restore view',
    'Fit',
  ]);
  expect(tools.filter((child) => child.separator).map((child) => child.text)).toEqual([
    'Zoom in',
    'Restore view',
  ]);
  const file = menus.find((menu) => menu.text === 'File')!.children!;
  expect(file.filter((child) => child.separator).length).toBe(1);
  expect(file[file.length - 1].separator).toBeUndefined();
  // the window knows the new items of the engine by their Tag
  const known = figureDefaultMenus(
    actions({ tool: 'edit' }),
    tree([
      ['figMenuEditCut', 'Cu&t'],
      ['figMenuEditSelectAll', '&Select All'],
      ['figMenuInsertZLabel', '&Z Label'],
      ['figMenuInsertLight', 'L&ight'],
    ])
  );
  expect(known.menus.map((menu) => menu.text)).toEqual([
    'Cut',
    'Select All',
    'Z label',
    'Light source',
  ]);
  expect(known.run(1)).toBe(true);
});
//=============================================================================
it('runs a menu of the user before a default menu with the same accelerator', () => {
  const defaults: MenuNode[] = [
    { handle: 1, text: 'File', children: [{ handle: 2, text: 'Save', accelerator: 'S' }] },
  ];
  const user: MenuNode[] = [
    { handle: 3, text: 'Run', children: [{ handle: 4, text: 'Store', accelerator: 's' }] },
  ];
  const bar = figureMenuBarMenus(defaults, user, false);
  expect(menuBarAcceleratorTarget(user, bar, ctrl('s'))).toBe(4);
  expect(menuBarAcceleratorTarget(undefined, bar, ctrl('s'))).toBe(2);
  expect(menuBarAcceleratorTarget(undefined, defaults, ctrl('s'))).toBe(2);
  // a figure inside a document shows no default menu: its keys run none
  expect(
    menuBarAcceleratorTarget(undefined, figureMenuBarMenus(defaults, [], true), ctrl('s'))
  ).toBe(null);
});
//=============================================================================
it('runs once an item asked for by a key and by the menu bar of the system', () => {
  let time = 1000;
  const once = menuRunGuard(250, () => time);
  expect(once(7, 'key')).toBe(true);
  time += 5;
  expect(once(7, 'menu')).toBe(false);
  // the key held down, each press followed by the system
  time += 30;
  expect(once(7, 'key')).toBe(true);
  time += 5;
  expect(once(7, 'menu')).toBe(false);
  // another item, the same source again, or later: a choice of its own
  expect(once(8, 'menu')).toBe(true);
  expect(once(8, 'menu')).toBe(true);
  time += 400;
  expect(once(8, 'key')).toBe(true);
  // the system first, then the page
  time += 1000;
  expect(once(9, 'menu')).toBe(true);
  time += 5;
  expect(once(9, 'key')).toBe(false);
});
//=============================================================================
it('takes the key of an accelerator from the browser and runs its item', () => {
  const bar: MenuNode[] = [
    {
      handle: 1,
      text: 'File',
      children: [
        { handle: 2, text: 'Save', accelerator: 'S' },
        { handle: 3, text: 'Print', accelerator: 'P', disabled: true },
      ],
    },
  ];
  let time = 0;
  const run = vi.fn();
  const accelerators = menuAccelerators(
    () => ({ user: undefined, bar }),
    run,
    menuRunGuard(250, () => time)
  );
  const save = ctrl('s');
  expect(accelerators.key(save)).toBe(true);
  expect(save.preventDefault).toHaveBeenCalled();
  expect(run).toHaveBeenCalledTimes(1);
  expect(run).toHaveBeenLastCalledWith(2);
  // the menu bar of the system asks for the same item: it does not run twice
  time += 10;
  accelerators.fromMenu(2);
  expect(run).toHaveBeenCalledTimes(1);
  // a key held down keeps the browser away but runs nothing more
  time += 500;
  const held = ctrl('s', { repeat: true });
  expect(accelerators.key(held)).toBe(true);
  expect(held.preventDefault).toHaveBeenCalled();
  expect(run).toHaveBeenCalledTimes(1);
  // a click in the menu bar of the system runs its item
  time += 500;
  accelerators.fromMenu(2);
  expect(run).toHaveBeenCalledTimes(2);
  // a disabled item and a key without item are left to the page
  const print = ctrl('p');
  expect(accelerators.key(print)).toBe(false);
  expect(print.preventDefault).not.toHaveBeenCalled();
  expect(accelerators.key(ctrl('q'))).toBe(false);
  expect(accelerators.key(ctrl('s', { ctrlKey: false }))).toBe(false);
  expect(run).toHaveBeenCalledTimes(2);
  // `before` runs ahead of the item, and only for an accelerator key
  const order: string[] = [];
  const ordered = menuAccelerators(
    () => ({ user: undefined, bar }),
    () => order.push('item')
  );
  expect(ordered.key(ctrl('s'), () => order.push('before'))).toBe(true);
  expect(ordered.key(ctrl('q'), () => order.push('before'))).toBe(false);
  expect(order).toEqual(['before', 'item']);
});
//=============================================================================
