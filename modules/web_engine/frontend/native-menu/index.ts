//=============================================================================
// Copyright (c) 2016-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Where the host shows the menus: in the menu bar of the system (macOS), or in a bar
// of the window (Windows).
export type NativeMenuPlacement = "system" | "window";
//=============================================================================
export interface NativeMenuItem {
  label?: string;
  action?: string;
  role?:
    | "hide"
    | "hideOthers"
    | "showAll"
    | "closeWindow"
    | "minimize"
    | "zoom";
  shortcut?: string;
  enabled?: boolean;
  checked?: boolean;
  // one of a set of items of which one is checked at a time
  radio?: boolean;
  // more about the item, for a bar that shows a tooltip
  tooltip?: string;
  separator?: boolean;
  items?: NativeMenuItem[];
  // for the hosts of that placement only: Exit has its place in the menu of the
  // application of the system, and in the File menu of a bar in the window
  only?: NativeMenuPlacement;
}
//=============================================================================
export interface NativeMenu {
  label: string;
  items: NativeMenuItem[];
  only?: NativeMenuPlacement;
}
//=============================================================================
// The first menu is the menu of the application. A host whose bar is in the window
// does not show it.
export interface NativeMenuDescriptor {
  menus: NativeMenu[];
  // the colors of the window, for a bar drawn in its frame
  scheme?: "light" | "dark";
  // for a window sized from its page: the window grows by the height of a bar drawn
  // in its frame, so the page keeps its size. Otherwise the window keeps its size.
  keepPageSize?: boolean;
}
//=============================================================================
interface NativeMenuMessage {
  type: "set";
  menus: NativeMenu[];
  scheme?: "light" | "dark";
  keepPageSize?: boolean;
}
//=============================================================================
interface NativeMenuMessageHandler {
  postMessage(message: NativeMenuMessage): void;
}
//=============================================================================
interface NativeMenuWindow extends Window {
  // set by a host whose bar is in the window
  webuiNativeMenu?: NativeMenuMessageHandler & { placement?: string };
  webkit?: {
    messageHandlers?: {
      webuiNativeMenu?: NativeMenuMessageHandler;
    };
  };
}
//=============================================================================
const ACTION_EVENT = "webui:native-menu-action";
const REFRESH_EVENT = "webui:native-menu-refresh";
function windowHandler(): NativeMenuMessageHandler | undefined {
  if (typeof window === "undefined") return undefined;
  const handler = (window as NativeMenuWindow).webuiNativeMenu;
  return typeof handler?.postMessage === "function" ? handler : undefined;
}
//=============================================================================
function systemHandler(): NativeMenuMessageHandler | undefined {
  if (typeof window === "undefined") return undefined;
  const handler = (window as NativeMenuWindow).webkit?.messageHandlers
    ?.webuiNativeMenu;
  return typeof handler?.postMessage === "function" ? handler : undefined;
}
//=============================================================================
export function nativeMenuPlacement(): NativeMenuPlacement | null {
  if (windowHandler()) return "window";
  return systemHandler() ? "system" : null;
}
//=============================================================================
export function isNativeMenuAvailable(): boolean {
  return nativeMenuPlacement() !== null;
}
//=============================================================================
// The menus a host of that placement shows: a bar in the window has no menu of the
// application, and each host leaves out what is for the other one.
export function nativeMenusFor(
  menus: NativeMenu[],
  placement: NativeMenuPlacement
): NativeMenu[] {
  const shown = placement === "window" ? menus.slice(1) : menus;
  return shown
    .filter((menu) => !menu.only || menu.only === placement)
    .map((menu) => ({
      label: menu.label,
      items: itemsFor(menu.items, placement),
    }));
}
//=============================================================================
export function publishNativeMenu(descriptor: NativeMenuDescriptor): boolean {
  if (!Array.isArray(descriptor.menus)) return false;
  const inWindow = windowHandler();
  const handler = inWindow ?? systemHandler();
  if (!handler) return false;
  try {
    const message: NativeMenuMessage = {
      type: "set",
      menus: nativeMenusFor(descriptor.menus, inWindow ? "window" : "system"),
    };
    // only a bar in the window has colors and a height to take
    if (inWindow && descriptor.scheme) message.scheme = descriptor.scheme;
    if (inWindow && descriptor.keepPageSize) message.keepPageSize = true;
    handler.postMessage(message);
    return true;
  } catch {
    return false;
  }
}
//=============================================================================
// Has the menus given to installNativeMenu described and published again.
export function refreshNativeMenu(): boolean {
  if (!isNativeMenuAvailable()) return false;
  window.dispatchEvent(new Event(REFRESH_EVENT));
  return true;
}
//=============================================================================
// Shows what `describe` gives in the native menu bar and runs its items with `execute`.
// The menus are described again after an item ran, when the host or refreshNativeMenu
// asks and, for a bar in the window, when the user may have changed them.
export function installNativeMenu(
  describe: () => NativeMenuDescriptor,
  execute: (action: string) => void
): () => void {
  if (!isNativeMenuAvailable()) return () => undefined;

  const inWindow = nativeMenuPlacement() === "window";
  let published = "";
  // The bar of a window is its own: its host hears only of menus that changed. The menu
  // bar of the system is shared between the windows, so its host is told each time.
  const publish = () => {
    const descriptor = describe();
    if (inWindow) {
      const text = JSON.stringify(descriptor);
      if (text === published) return;
      published = text;
    }
    publishNativeMenu(descriptor);
  };
  const onAction = (event: Event) => {
    const action = String(
      (event as CustomEvent<{ action?: string }>).detail?.action ?? ""
    );
    if (!action) return;
    execute(action);
    window.setTimeout(publish, 0);
  };

  window.addEventListener(ACTION_EVENT, onAction);
  window.addEventListener(REFRESH_EVENT, publish);
  publish();
  const stopFollowing = inWindow ? followPage(publish) : undefined;

  return () => {
    window.removeEventListener(ACTION_EVENT, onAction);
    window.removeEventListener(REFRESH_EVENT, publish);
    stopFollowing?.();
  };
}
//=============================================================================
// A bar in the window has no moment of its own to ask the page for its menus, as the menu
// bar of the system has when a window comes to the front. So the page looks at them again
// once the user stops typing and clicking, and at once when the user goes for the bar:
// the pointer leaves the page, or Alt or F10 is pressed.
const IDLE_MS = 200;
function followPage(look: () => void): () => void {
  let pending: number | undefined;
  const lookNow = () => {
    window.clearTimeout(pending);
    pending = undefined;
    look();
  };
  const lookWhenIdle = () => {
    window.clearTimeout(pending);
    pending = window.setTimeout(lookNow, IDLE_MS);
  };
  const onKeyDown = (event: KeyboardEvent) => {
    if (event.key === "Alt" || event.key === "F10") lookNow();
  };
  const root = document.documentElement;
  window.addEventListener("pointerup", lookWhenIdle, true);
  window.addEventListener("keyup", lookWhenIdle, true);
  window.addEventListener("keydown", onKeyDown, true);
  root.addEventListener("pointerleave", lookNow);
  return () => {
    window.clearTimeout(pending);
    window.removeEventListener("pointerup", lookWhenIdle, true);
    window.removeEventListener("keyup", lookWhenIdle, true);
    window.removeEventListener("keydown", onKeyDown, true);
    root.removeEventListener("pointerleave", lookNow);
  };
}
//=============================================================================
function itemsFor(
  items: NativeMenuItem[],
  placement: NativeMenuPlacement
): NativeMenuItem[] {
  const kept: NativeMenuItem[] = [];
  for (const item of items) {
    if (item.only && item.only !== placement) continue;
    if (item.separator) {
      // no separator at the start of a list, nor after another one
      if (kept.length > 0 && !kept[kept.length - 1].separator) {
        kept.push({ separator: true });
      }
      continue;
    }
    const shown: NativeMenuItem = { ...item };
    delete shown.only;
    if (item.items) shown.items = itemsFor(item.items, placement);
    kept.push(shown);
  }
  // nor at its end
  if (kept.length > 0 && kept[kept.length - 1].separator) kept.pop();
  return kept;
}
//=============================================================================
