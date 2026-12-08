//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Dynamic-port Logic block: NOT negates a single input, the other operators
// reduce Inputs ports. The image renderer is reused from the manifest so the
// palette icon is preserved (the module registry overrides the manifest entry).
/* eslint-disable @typescript-eslint/no-explicit-any */
import logicManifest from '../../../../../nflow_blocks/libraries/logic/library.json';
import { buildRegistryFromManifest } from '../generic-block-renderer.js';
//=============================================================================
const WIDTH = 80;
const HEIGHT = 80;
const PITCH = 20;
//=============================================================================
export function logicInputCount(params: any): number {
  if (String(params?.Operator ?? 'AND') === 'NOT') return 1;
  const count = parseInt(String(params?.Inputs ?? 2), 10);
  return Math.max(1, Math.min(64, Number.isFinite(count) ? count : 2));
}
//=============================================================================
export function logicResizer(blockDef: any): void {
  const n = logicInputCount(blockDef.params);
  blockDef.width = WIDTH;
  blockDef.height = Math.max(HEIGHT, PITCH * (n + 1));
  const h = blockDef.height;
  blockDef.dynamicInputs = Array.from({ length: n }, (_, i) => ({
    x: 0,
    y: h / 2 + (i - (n - 1) / 2) * PITCH,
    side: 'left',
  }));
  blockDef.dynamicOutputs = [{ x: WIDTH, y: h / 2, side: 'right' }];
}
//=============================================================================
const manifestDefs = buildRegistryFromManifest({
  ...logicManifest,
  _dir: 'logic',
} as any).getDefinitions();
export const blockDefinitions = {
  Logic: {
    render: manifestDefs['Logic']?.render,
    resize: logicResizer,
  },
};
//=============================================================================
