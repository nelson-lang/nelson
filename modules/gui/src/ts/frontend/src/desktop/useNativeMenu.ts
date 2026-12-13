//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useEffect, useRef } from 'react';
import {
  installNativeMenu,
  refreshNativeMenu,
  type NativeMenuDescriptor,
} from '@nelson/native-menu';
//=============================================================================
// Shows what `describe` gives in the native menu bar of the window and runs its items.
// The bar is brought up to date each time `describe` changes: memoize it to publish less.
export function useNativeMenu(
  active: boolean,
  describe: () => NativeMenuDescriptor,
  execute: (action: string) => void
): void {
  const live = useRef({ describe, execute });
  live.current = { describe, execute };
  useEffect(() => {
    if (!active) return undefined;
    return installNativeMenu(
      () => live.current.describe(),
      (action) => live.current.execute(action)
    );
  }, [active]);
  useEffect(() => {
    if (active) refreshNativeMenu();
  }, [active, describe]);
}
//=============================================================================
