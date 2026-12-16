//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useEffect, useLayoutEffect, useState } from 'react';
import type { RefObject } from 'react';
//=============================================================================
// The figure toolbar stays on one line. When it does not fit, it gets denser,
// one step at a time:
// 1: no View caption before the view presets;
// 2: Fit, Restore view and Properties show their icon only;
// 3: the navigation tools show their icon only;
// 4: Fit, Restore view and the view presets move to the ••• menu;
// 5: Undo, Redo and Properties move there too, Export loses its arrow, and the
//    navigation tools scroll if the row is still too wide.
export const MAX_TOOLBAR_DENSITY = 5;
//=============================================================================
// The first density at which the toolbar does not overflow, the densest if none.
export function fitToolbarDensity(overflows: (density: number) => boolean): number {
  let density = 0;
  while (density < MAX_TOOLBAR_DENSITY && overflows(density)) {
    density++;
  }
  return density;
}
//=============================================================================
// The steps reached at a density, for CSS word matching: [data-dense~='d3'].
export function toolbarDenseSteps(density: number): string {
  return Array.from({ length: density }, (_, k) => `d${k + 1}`).join(' ');
}
//=============================================================================
// Measures the row on every change of its width or of `content`: the header takes
// each density in turn (data-dense) until the row fits, before the frame is painted.
export function useToolbarDensity(
  header: RefObject<HTMLElement | null>,
  row: RefObject<HTMLElement | null>,
  content: string
): number {
  const [density, setDensity] = useState(0);
  const [width, setWidth] = useState(0);
  useEffect(() => {
    const element = header.current;
    if (!element || typeof ResizeObserver === 'undefined') return;
    const observer = new ResizeObserver((entries) => {
      setWidth(Math.round(entries[0]?.contentRect.width ?? 0));
    });
    observer.observe(element);
    return () => observer.disconnect();
  }, [header]);
  useLayoutEffect(() => {
    const element = header.current;
    const line = row.current;
    if (!element || !line || width <= 0) return;
    const fitted = fitToolbarDensity((level) => {
      element.dataset.dense = toolbarDenseSteps(level);
      return line.scrollWidth > line.clientWidth + 1;
    });
    element.dataset.dense = toolbarDenseSteps(fitted);
    setDensity(fitted);
  }, [header, row, width, content]);
  return density;
}
//=============================================================================
