//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import {
  installNativeMenu,
  isNativeMenuAvailable,
  nativeMenuPlacement,
  refreshNativeMenu,
  type NativeMenu,
  type NativeMenuDescriptor,
  type NativeMenuItem,
} from '@nelson/native-menu';
import { t } from '../utils/i18n.js';
import {
  handleMenuAction,
  populateOpenRecentMenu,
  updateSelectedBlockHelpAction,
} from './menu-handlers.js';
import { getRecentFiles } from './recent-files.js';
//=============================================================================
const separator = (): NativeMenuItem => ({ separator: true });
const action = (label: string, name: string, shortcut?: string): NativeMenuItem => ({
  label: t(label),
  action: name,
  shortcut,
});
//=============================================================================
function recentItems(): NativeMenuItem[] {
  const items: NativeMenuItem[] = getRecentFiles().map((path) => ({
    label: path.split(/[\\/]/).pop() || path,
    action: `openRecent:${encodeURIComponent(path)}`,
  }));
  items.push({
    label: t('Clear Recent'),
    action: 'clearRecent',
    enabled: items.length > 0,
  });
  return items;
}
//=============================================================================
// The menus NFlow gives its host: the ones of its page for a bar in the window, the ones
// written here for the menu bar of the system.
export function nflowNativeMenuDescriptor(): NativeMenuDescriptor {
  return nativeMenuPlacement() === 'window' ? pageMenuDescriptor() : systemMenuDescriptor();
}
//=============================================================================
// A bar in the window shows the menus of the page: they are read from its menu bar, which
// stays in the document, hidden. The page keeps them up to date as before.
export function pageMenuDescriptor(): NativeMenuDescriptor {
  // the page fills these two when it opens their menu
  populateOpenRecentMenu();
  updateSelectedBlockHelpAction();
  // the first menu is the one of the application: a bar in the window does not show it
  const menus: NativeMenu[] = [{ label: 'NFlow', items: [] }];
  const bar = document.querySelector('.titlebar .menubar');
  for (const top of bar ? Array.from(bar.children) : []) {
    const list = childWithClass(top, 'menubar-dropdown');
    if (list) menus.push({ label: pageMenuLabel(top), items: pageMenuItems(list) });
  }
  // what was just read, and the two updates above, need no other look
  pageMenuObserver?.takeRecords();
  return { menus, scheme: pageScheme() };
}
//=============================================================================
function systemMenuDescriptor(): NativeMenuDescriptor {
  return {
    menus: [
      {
        label: 'NFlow',
        items: [
          action('About', 'about'),
          separator(),
          { label: t('Hide NFlow'), role: 'hide', shortcut: 'cmd+h' },
          { label: t('Hide Others'), role: 'hideOthers', shortcut: 'alt+cmd+h' },
          { label: t('Show All'), role: 'showAll' },
          separator(),
          { label: t('Close NFlow'), role: 'closeWindow', shortcut: 'cmd+w' },
        ],
      },
      {
        label: t('File'),
        items: [
          action('New', 'new', 'cmd+n'),
          separator(),
          action('Open...', 'open', 'cmd+o'),
          { label: t('Open Recent'), items: recentItems() },
          separator(),
          action('Import...', 'import'),
          action('Import FMU...', 'importFmu'),
          separator(),
          action('Save', 'save', 'cmd+s'),
          action('Save As...', 'saveAs', 'shift+cmd+s'),
          action('Export as SSP...', 'exportSsp'),
          action('Export as FMU...', 'exportFmu'),
          {
            label: t('Export Model to Image'),
            items: [action('SVG', 'export-svg'), action('PNG', 'export-png')],
          },
          separator(),
          { label: t('Close Window'), role: 'closeWindow', shortcut: 'cmd+w' },
        ],
      },
      {
        label: t('Edit'),
        items: [
          action('Undo', 'undo', 'cmd+z'),
          action('Redo', 'redo', 'shift+cmd+z'),
          separator(),
          action('Cut', 'cut', 'cmd+x'),
          action('Copy', 'copy', 'cmd+c'),
          action('Paste', 'paste', 'cmd+v'),
          action('Delete', 'delete'),
          separator(),
          action('Auto-arrange Blocks', 'autoArrange', 'shift+cmd+l'),
        ],
      },
      {
        label: t('View'),
        items: [
          action('Reset View', 'resetView', 'cmd+0'),
          action('Zoom In', 'zoomIn', 'cmd+='),
          action('Zoom Out', 'zoomOut', 'cmd+-'),
          separator(),
          action('Console', 'toggleConsole'),
          action('Minimap', 'toggleMinimap'),
        ],
      },
      {
        label: t('Window'),
        items: [
          { label: t('Minimize'), role: 'minimize', shortcut: 'cmd+m' },
          { label: t('Zoom'), role: 'zoom' },
        ],
      },
      {
        label: t('Help'),
        items: [action('About', 'about')],
      },
    ],
  };
}
//=============================================================================
// Where the host has a native menu bar (the one of the system on macOS, one in the window
// on Windows), NFlow puts its menus there and hides the title bar of its page: the window
// already shows the name of the model.
let removeNativeMenuListeners: (() => void) | undefined;
export function installNFlowNativeMenu(): boolean {
  if (!isNativeMenuAvailable()) return false;
  removeNativeMenuListeners?.();
  const removeActions = installNativeMenu(nflowNativeMenuDescriptor, handleMenuAction);
  const stopWatching = nativeMenuPlacement() === 'window' ? watchPageMenus() : undefined;
  removeNativeMenuListeners = () => {
    removeActions();
    stopWatching?.();
  };
  const titlebar = document.querySelector<HTMLElement>('.titlebar');
  if (titlebar) titlebar.style.display = 'none';
  return true;
}
//=============================================================================
export function refreshNFlowNativeMenu(): boolean {
  return refreshNativeMenu();
}
//=============================================================================
function childWithClass(parent: Element, name: string): HTMLElement | undefined {
  return Array.from(parent.children).find(
    (child): child is HTMLElement => child instanceof HTMLElement && child.classList.contains(name)
  );
}
//=============================================================================
// The text of an item of the page: its first span that is not its shortcut.
function pageMenuLabel(item: Element): string {
  const label = Array.from(item.children).find(
    (child) => child.tagName === 'SPAN' && !child.classList.contains('shortcut')
  );
  return label?.textContent?.trim() ?? '';
}
//=============================================================================
function pageMenuItems(list: Element): NativeMenuItem[] {
  const items: NativeMenuItem[] = [];
  for (const child of Array.from(list.children)) {
    if (!(child instanceof HTMLElement) || child.hidden) continue;
    if (child.classList.contains('menubar-divider')) {
      items.push({ separator: true });
      continue;
    }
    if (!child.classList.contains('menubar-item')) {
      // a group the page shows or hides as one
      items.push(...pageMenuItems(child));
      continue;
    }
    const item: NativeMenuItem = {
      label: pageMenuLabel(child),
      enabled:
        !child.classList.contains('disabled') && child.getAttribute('aria-disabled') !== 'true',
    };
    const nested = childWithClass(child, 'menubar-dropdown');
    if (nested) {
      item.items = pageMenuItems(nested);
    } else {
      if (child.dataset.action) item.action = child.dataset.action;
      const shortcut = childWithClass(child, 'shortcut')?.textContent?.trim();
      if (shortcut) item.shortcut = shortcut;
    }
    items.push(item);
  }
  return items;
}
//=============================================================================
// Dark when the title bar of the page, where the page draws its menus, is dark.
function pageScheme(): 'light' | 'dark' {
  const titlebar = document.querySelector('.titlebar');
  const color = titlebar ? getComputedStyle(titlebar).backgroundColor : '';
  const rgb = (color.match(/\d+(\.\d+)?/g) ?? []).map(Number);
  // no color of its own: taken as light
  if (rgb.length < 3 || rgb[3] === 0) return 'light';
  return 0.299 * rgb[0] + 0.587 * rgb[1] + 0.114 * rgb[2] < 128 ? 'dark' : 'light';
}
//=============================================================================
// The library looks at the menus again after the inputs of the user. This publishes them
// when the page changes them, or its colors, with no input: a simulation that ends,
// another language.
let pageMenuObserver: MutationObserver | undefined;
function watchPageMenus(): () => void {
  let pending: number | undefined;
  const observer = new MutationObserver(() => {
    if (pending !== undefined) return;
    pending = window.setTimeout(() => {
      pending = undefined;
      refreshNativeMenu();
    }, 50);
  });
  const bar = document.querySelector('.titlebar .menubar');
  if (bar) {
    observer.observe(bar, {
      subtree: true,
      childList: true,
      characterData: true,
      attributes: true,
      attributeFilter: ['class', 'aria-disabled', 'hidden', 'data-action'],
    });
  }
  observer.observe(document.documentElement, {
    attributes: true,
    attributeFilter: ['data-theme'],
  });
  pageMenuObserver = observer;
  return () => {
    observer.disconnect();
    pageMenuObserver = undefined;
    window.clearTimeout(pending);
  };
}
//=============================================================================
