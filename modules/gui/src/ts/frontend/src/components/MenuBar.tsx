//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useCallback, useState, useSyncExternalStore } from 'react';
import { useMenuDismiss } from './useMenuDismiss';
import { getDockApi, listOpenPanels, subscribeDock } from '../desktop/desktop';
import { executeDesktopAction } from '../desktop/actions';
import { useShellVisibility } from '../desktop/shellState';
import { handleMenuKeyDown } from '../desktop/menuKeyboard';
import { t } from '../i18n';
import { MenuContents } from './MenuContents';
import { getDesktopCapabilities, subscribeDesktopCapabilities } from '../desktop/capabilities';
import {
  desktopUsesNativeMenu,
  nelsonNativeMenuDescriptor,
  nelsonPageMenus,
} from '../desktop/nativeMenu';
import { useNativeMenu } from '../desktop/useNativeMenu';
import { getActiveScheme, subscribeScheme } from '../desktop/theme';
//=============================================================================
interface MenuItemProps {
  children: JSX.Element;
  label: string;
  name: string;
  open: string | null;
  setOpen: (name: string | null) => void;
}
//=============================================================================
export function MenuItem({ children, label, name, open, setOpen }: MenuItemProps): JSX.Element {
  const focusTrigger = () =>
    document
      .querySelector<HTMLButtonElement>(`.menubar__item[data-menu="${name}"] > button`)
      ?.focus();
  const openAndFocus = () => {
    setOpen(name);
    setTimeout(() =>
      document
        .querySelector<HTMLButtonElement>(`.menubar__item[data-menu="${name}"] .menu button`)
        ?.focus()
    );
  };
  return (
    <div className="menubar__item" data-menu={name}>
      <button
        type="button"
        role="menuitem"
        aria-haspopup="menu"
        aria-expanded={open === name}
        onClick={() => setOpen(open === name ? null : name)}
        onKeyDown={(event) => {
          if (event.key === 'ArrowDown') {
            event.preventDefault();
            openAndFocus();
          }
        }}
      >
        {label}
      </button>
      {open === name ? (
        <div
          className="menu"
          role="menu"
          onKeyDown={(event) =>
            handleMenuKeyDown(event, () => {
              setOpen(null);
              setTimeout(focusTrigger);
            })
          }
        >
          {children}
        </div>
      ) : null}
    </div>
  );
}
//=============================================================================
export function MenuBar(): JSX.Element {
  const [open, setOpen] = useState<string | null>(null);
  useShellVisibility();
  // the menus list what the desktop can do: they are drawn again when that changes
  useSyncExternalStore(
    subscribeDesktopCapabilities,
    getDesktopCapabilities,
    getDesktopCapabilities
  );
  useSyncExternalStore(
    subscribeDock,
    () =>
      `${getDockApi()?.activePanel?.id ?? ''}:${listOpenPanels()
        .map((panel) => panel.id)
        .join(',')}`,
    () => ''
  );
  // a bar in the window takes the colors of the desktop
  useSyncExternalStore(subscribeScheme, getActiveScheme, getActiveScheme);
  const nativeMenu = desktopUsesNativeMenu();
  // a new function at each render: the native bar follows every change of the desktop
  useNativeMenu(nativeMenu, () => nelsonNativeMenuDescriptor(), executeDesktopAction);
  // without a native bar the page draws the same menus
  const menus = nativeMenu ? [] : nelsonPageMenus();
  const names = menus.map((_, index) => `menu${index}`);

  // Close the open menu on a pointer down outside the bar or on Escape.
  const close = useCallback(() => setOpen(null), []);
  useMenuDismiss(!!open && !nativeMenu, close, '.menubar');
  const run = (id: string) => {
    executeDesktopAction(id);
    close();
  };
  const onTopKeyDown = (event: React.KeyboardEvent) => {
    if (event.key === 'Escape') return close();
    if (!open || (event.key !== 'ArrowLeft' && event.key !== 'ArrowRight')) return;
    event.preventDefault();
    const current = names.indexOf(open);
    const delta = event.key === 'ArrowRight' ? 1 : -1;
    const next = names[(current + delta + names.length) % names.length];
    setOpen(next);
    document
      .querySelector<HTMLButtonElement>(`.menubar__item[data-menu="${next}"] > button`)
      ?.focus();
  };

  if (nativeMenu) return <></>;

  return (
    <div
      className="menubar"
      role="menubar"
      aria-label={t('Application menu')}
      data-focus-zone="menubar"
      onKeyDown={onTopKeyDown}
    >
      <span className="menubar__brand">Nelson</span>
      {menus.map((menu, index) => (
        <MenuItem
          key={names[index]}
          name={names[index]}
          label={menu.label}
          open={open}
          setOpen={setOpen}
        >
          <MenuContents items={menu.items} run={run} />
        </MenuItem>
      ))}
      <div className="menubar__spacer" />
    </div>
  );
}
//=============================================================================
