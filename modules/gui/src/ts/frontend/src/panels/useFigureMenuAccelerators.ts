//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useEffect, useRef, type RefObject } from 'react';
import type { MenuNode } from '../rpc/types';
import { menuAccelerators, type MenuAcceleratorKey } from './figureDefaultMenus';
import { isFigureFormTarget } from './figureShortcuts';
//=============================================================================
interface Options {
  standalone: boolean;
  panel: RefObject<HTMLElement | null>;
  userMenus: MenuNode[] | undefined;
  menuBar: MenuNode[];
  run: (handle: number) => void;
}
type TargetedKey = MenuAcceleratorKey & { target: EventTarget | null };
//=============================================================================
// The Ctrl+key (Cmd+key) accelerators of the menu bar of a figure. A key typed in a
// field of the figure stays there. A figure window takes them wherever its focus is; a
// figure docked in the desktop takes them through `key`, while it has the focus.
export function useFigureMenuAccelerators(options: Options): {
  key: (event: TargetedKey, before?: () => void) => boolean;
  fromMenu: (handle: number) => void;
} {
  const live = useRef(options);
  live.current = options;
  const handlers = useRef<ReturnType<typeof useFigureMenuAccelerators> | null>(null);
  if (handlers.current === null) {
    const accelerators = menuAccelerators(
      () => ({ user: live.current.userMenus, bar: live.current.menuBar }),
      (handle) => live.current.run(handle)
    );
    handlers.current = {
      key: (event, before) => !isFigureFormTarget(event.target) && accelerators.key(event, before),
      fromMenu: accelerators.fromMenu,
    };
  }
  const { standalone } = options;
  useEffect(() => {
    if (!standalone) return undefined;
    const onKey = (event: KeyboardEvent) => {
      // the panel takes the keys typed inside it
      const target = event.target;
      if (event.defaultPrevented) return;
      if (target instanceof Node && live.current.panel.current?.contains(target)) return;
      handlers.current?.key(event);
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [standalone]);
  return handlers.current;
}
//=============================================================================
