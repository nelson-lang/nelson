//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import {
  isNativeMenuAvailable,
  nativeMenusFor,
  type NativeMenu,
  type NativeMenuDescriptor,
  type NativeMenuItem,
} from '@nelson/native-menu';
import { desktopActions, type DesktopAction } from './actions';
import { NATIVE_APPLICATION_MENU, nativeHideItems } from './nativeApplicationMenu';
import { isMacPlatform } from './platform';
import { getActiveScheme } from './theme';
import { t } from '../i18n';
//=============================================================================
const separator = (): NativeMenuItem => ({ separator: true });
function nativeShortcut(shortcut: string | undefined): string | undefined {
  if (!shortcut) return undefined;
  return shortcut
    .replace('⇧', 'shift+')
    .replace('⌘', 'cmd+')
    .replace(/^Ctrl\+/i, 'ctrl+')
    .toLowerCase();
}
//=============================================================================
function actionItem(action: DesktopAction): NativeMenuItem {
  return {
    label: action.title,
    action: action.id,
    shortcut: nativeShortcut(action.shortcut),
    enabled: action.enabled !== false,
    checked: action.checked,
    tooltip: action.tooltip,
  };
}
//=============================================================================
function descriptorItems(actions: DesktopAction[]) {
  const byId = new Map(actions.map((action) => [action.id, action]));
  const item = (id: string): NativeMenuItem => {
    const action = byId.get(id);
    return action ? actionItem(action) : { label: id, action: id, enabled: false };
  };
  const category = (name: string): NativeMenuItem[] =>
    actions.filter((action) => action.category === name).map(actionItem);
  return { item, category };
}
//=============================================================================
// The menus of the desktop, for the menu bar of the system or for a bar in the window.
// The menu bar of the system has a menu of the application for About and Quit; a bar in
// the window lists them in Help and in File.
export function nelsonNativeMenuDescriptor(): NativeMenuDescriptor {
  const actions = desktopActions();
  const { category, item } = descriptorItems(actions);
  const recent = category('Recent File');
  const savedLayouts = category('Saved Layout');
  const removeLayouts = category('Remove Layout');
  const openPanels = actions
    .filter((action) => action.category === 'Window' && action.id.startsWith('window.panel:'))
    .map(actionItem);
  const windowItems = [
    'window.terminal',
    'file.editor',
    'window.nflow',
    'tools.packageManager',
    'window.tile',
  ]
    .filter((id) => actions.some((action) => action.id === id))
    .map(item);

  return {
    scheme: getActiveScheme(),
    menus: [
      {
        label: NATIVE_APPLICATION_MENU,
        items: [
          item('help.about'),
          { ...item('edit.preferences'), shortcut: 'cmd+,' },
          separator(),
          ...nativeHideItems(),
          separator(),
          { ...item('file.exit'), label: t('Quit Nelson'), shortcut: 'cmd+q' },
        ],
      },
      {
        label: t('&File'),
        items: [
          {
            label: t('New'),
            items: [
              item('file.newScript'),
              item('file.newNotebook'),
              item('file.newFunction'),
              item('file.newFigure'),
            ],
          },
          separator(),
          item('file.execute'),
          item('file.openEditor'),
          item('file.import'),
          separator(),
          item('file.changeDirectory'),
          item('file.displayDirectory'),
          item('file.setpath'),
          separator(),
          item('file.loadWorkspace'),
          item('file.saveWorkspace'),
          { label: t('Recent Files'), items: recent },
          separator(),
          { ...item('file.exit'), only: 'window' },
        ],
      },
      {
        label: t('&Edit'),
        items: [
          item('edit.selectAll'),
          separator(),
          item('edit.clearConsole'),
          item('edit.clearWorkspace'),
          separator(),
          item('edit.preferences'),
        ],
      },
      {
        label: t('&View'),
        items: [
          ...category('View'),
          separator(),
          {
            label: t('Theme'),
            items: category('Theme').map((theme) => ({ ...theme, radio: true })),
          },
          separator(),
          {
            label: t('Layout'),
            items: [
              ...category('Layout'),
              ...savedLayouts,
              ...(removeLayouts.length ? [separator(), ...removeLayouts] : []),
            ],
          },
        ],
      },
      {
        label: t('&Window'),
        items: [...windowItems, ...(openPanels.length ? [separator(), ...openPanels] : [])],
      },
      {
        label: t('&Help'),
        items: [
          item('help.documentation'),
          item('help.examples'),
          item('help.checkUpdates'),
          separator(),
          item('help.website'),
          item('help.modulesRegistry'),
          item('help.issues'),
          separator(),
          { ...item('help.about'), only: 'window' },
        ],
      },
    ],
  };
}
//=============================================================================
// Where the host has a native menu bar (the one of the system on macOS, one in the window
// on Windows), the desktop puts its menus there instead of drawing a bar in the page.
export function desktopUsesNativeMenu(): boolean {
  return isNativeMenuAvailable();
}
//=============================================================================
// The menus of the bar the page draws where the host has none: those of a bar in the window.
export function nelsonPageMenus(): NativeMenu[] {
  return nativeMenusFor(nelsonNativeMenuDescriptor().menus, 'window');
}
//=============================================================================
// A shortcut of the descriptor ('ctrl+shift+p') as the desktop writes its shortcuts:
// 'Ctrl+Shift+P', and with the signs of the keys on macOS.
export function shortcutText(shortcut: string, mac = isMacPlatform()): string {
  // the key can be '+' itself
  const cut = shortcut.lastIndexOf('+', shortcut.length - 2);
  const key = shortcut.slice(cut + 1).toUpperCase();
  const names = mac ? MAC_MODIFIER_SIGNS : MODIFIER_NAMES;
  const modifiers = cut < 0 ? [] : shortcut.slice(0, cut).split('+');
  const texts = modifiers.map((modifier) => names[modifier] ?? modifier);
  return mac ? `${texts.join('')}${key}` : [...texts, key].join('+');
}
//=============================================================================
const MODIFIER_NAMES: Record<string, string> = {
  ctrl: 'Ctrl',
  cmd: 'Ctrl',
  alt: 'Alt',
  shift: 'Shift',
};
const MAC_MODIFIER_SIGNS: Record<string, string> = { ctrl: '⌃', alt: '⌥', shift: '⇧', cmd: '⌘' };
//=============================================================================
