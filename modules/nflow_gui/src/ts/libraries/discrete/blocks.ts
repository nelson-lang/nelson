//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Discrete blocks whose ports follow their parameters: the Delay (length,
// enable, reset and initial condition ports) and the DiscreteIntegrator
// (reset and initial condition ports, saturation and state outputs). The image
// renderer is reused from the manifest so the palette icon is preserved.
/* eslint-disable @typescript-eslint/no-explicit-any */
import discreteManifest from '../../../../../nflow_blocks/libraries/discrete/library.json';
import { buildRegistryFromManifest } from '../generic-block-renderer.js';
import {
  delayPortCount,
  discreteIntegratorPortCount,
  type PortCounts,
} from '../../blocks/port-rebuild.js';
//=============================================================================
const WIDTH = 80;
const HEIGHT = 80;
const PITCH = 20;
//=============================================================================
function placePorts(blockDef: any, counts: PortCounts): void {
  const n = Math.max(counts.inputs, counts.outputs);
  blockDef.width = WIDTH;
  blockDef.height = Math.max(HEIGHT, PITCH * (n + 1));
  const h = blockDef.height;
  const y = (i: number, count: number) => h / 2 + (i - (count - 1) / 2) * PITCH;
  blockDef.dynamicInputs = Array.from({ length: counts.inputs }, (_, i) => ({
    x: 0,
    y: y(i, counts.inputs),
    side: 'left',
  }));
  blockDef.dynamicOutputs = Array.from({ length: counts.outputs }, (_, i) => ({
    x: WIDTH,
    y: y(i, counts.outputs),
    side: 'right',
  }));
}
//=============================================================================
export function delayResizer(blockDef: any): void {
  placePorts(blockDef, delayPortCount(blockDef.params || {}));
}
//=============================================================================
export function discreteIntegratorResizer(blockDef: any): void {
  placePorts(blockDef, discreteIntegratorPortCount(blockDef.params || {}));
}
//=============================================================================
// Built like the palette registry (no _dir: that would rewrite the image
// sources of every block of the shared manifest).
const manifestDefs = buildRegistryFromManifest(discreteManifest as any).getDefinitions();
export const blockDefinitions = {
  Delay: {
    render: manifestDefs['Delay']?.render,
    resize: delayResizer,
  },
  DiscreteIntegrator: {
    render: manifestDefs['DiscreteIntegrator']?.render,
    resize: discreteIntegratorResizer,
  },
};
//=============================================================================
