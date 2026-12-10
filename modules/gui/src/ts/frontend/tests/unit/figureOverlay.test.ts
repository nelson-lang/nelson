//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { expect, it } from 'vitest';
import { FIGURE_OVERLAY_CLASS, figureOverlayOf } from '../../src/panels/figureOverlay';
//=============================================================================
it('finds the one overlay of the stage from a layer of a mode', () => {
  const stage = document.createElement('div');
  const zoomLayer = document.createElement('div');
  const overlay = document.createElement('div');
  overlay.className = FIGURE_OVERLAY_CLASS;
  stage.append(zoomLayer, overlay);
  expect(figureOverlayOf(zoomLayer)).toBe(overlay);
  expect(figureOverlayOf(stage)).toBe(overlay);
  // an overlay deeper down is not the one of this stage
  const lone = document.createElement('div');
  const inner = document.createElement('div');
  const nested = document.createElement('div');
  nested.className = FIGURE_OVERLAY_CLASS;
  inner.append(nested);
  lone.append(inner);
  expect(figureOverlayOf(lone)).toBe(lone);
});
//=============================================================================
