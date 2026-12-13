//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useCallback, useSyncExternalStore } from 'react';
import {
  isNativeMenuAvailable,
  type NativeMenu,
  type NativeMenuDescriptor,
  type NativeMenuItem,
} from '@nelson/native-menu';
import type { MenuNode } from '../rpc/types';
import { NATIVE_APPLICATION_MENU, nativeHideItems } from '../desktop/nativeApplicationMenu';
import { getActiveScheme, subscribeScheme, type Scheme } from '../desktop/theme';
import { useNativeMenu } from '../desktop/useNativeMenu';
import { menuDisplayText } from './figureDefaultMenus';
//=============================================================================
// Where the host has a native menu bar (the one of the system on macOS, one in the window
// on Windows), a figure window puts its menus there instead of drawing a bar in the page.
// A figure docked in the desktop or shown inside a document shares its window: its menus
// stay in the page.
export function figureUsesNativeMenu(standalone: boolean): boolean {
  return standalone && isNativeMenuAvailable();
}
//=============================================================================
// The menus of a figure as the host takes them: the menu of the application, then one
// menu per menu of the bar. An item carries the handle of its uimenu as its action.
// `scheme` gives a bar in the window the colors of the figure window. The window is sized
// from the page (Position is the drawing area), so the page keeps its size under the bar.
export function figureNativeMenuDescriptor(
  menus: MenuNode[],
  scheme?: Scheme
): NativeMenuDescriptor {
  const application: NativeMenu = { label: NATIVE_APPLICATION_MENU, items: nativeHideItems() };
  return {
    ...(scheme ? { scheme } : {}),
    keepPageSize: true,
    menus: [
      application,
      ...menus.map((menu) => ({
        label: menuDisplayText(menu.text),
        // a menu of the bar opens a list: one without children lists itself
        items: hasChildren(menu) ? nativeItems(menu.children!) : [nativeItem(menu)],
      })),
    ],
  };
}
//=============================================================================
// The handle an action of the menu bar of the system stands for; null for another action.
export function nativeMenuHandle(action: string): number | null {
  if (!/^-?\d+$/.test(action)) return null;
  return Number(action);
}
//=============================================================================
// Keeps the native menu bar in step with the menus and the colors of the figure window and
// runs its items.
export function useFigureNativeMenu(
  active: boolean,
  menus: MenuNode[],
  onSelect: (handle: number) => void
): void {
  const scheme = useSyncExternalStore(subscribeScheme, getActiveScheme, getActiveScheme);
  const describe = useCallback(() => figureNativeMenuDescriptor(menus, scheme), [menus, scheme]);
  useNativeMenu(active, describe, (action) => {
    const handle = nativeMenuHandle(action);
    if (handle !== null) onSelect(handle);
  });
}
//=============================================================================
function hasChildren(node: MenuNode): boolean {
  return !!node.children && node.children.length > 0;
}
//=============================================================================
function nativeItem(node: MenuNode): NativeMenuItem {
  const item: NativeMenuItem = { label: menuDisplayText(node.text), enabled: !node.disabled };
  if (hasChildren(node)) {
    item.items = nativeItems(node.children!);
    return item;
  }
  item.action = String(node.handle);
  if (node.checked) item.checked = true;
  if (node.accelerator) item.shortcut = `cmd+${node.accelerator.toLowerCase()}`;
  return item;
}
//=============================================================================
function nativeItems(nodes: MenuNode[]): NativeMenuItem[] {
  const items: NativeMenuItem[] = [];
  for (const node of nodes) {
    // Separator 'on' draws a line above the item
    if (node.separator && items.length > 0) items.push({ separator: true });
    items.push(nativeItem(node));
  }
  return items;
}
//=============================================================================
