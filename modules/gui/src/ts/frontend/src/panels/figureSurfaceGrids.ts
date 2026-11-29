//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { FigureSurfaceChannel, FigureSurfaceGrid } from '../rpc/types';
import { base64Bytes } from './figureRasterBytes';
//=============================================================================
// Arrays of the surface grids a page holds, keyed by grid id, array name and revision.
// A frame carries an array only when its revision changed, so the rest comes from here.
export type FigureSurfaceResources = Map<string, Float32Array | Uint8Array>;
//=============================================================================
const resourceKey = (id: number, name: string, revision: string): string =>
  `${id}:${name}:${revision}`;
//=============================================================================
function floatValues(channel: FigureSurfaceChannel): Float32Array | null {
  if (channel.values) return channel.values;
  if (channel.base64 === undefined) return null;
  const bytes = base64Bytes(channel.base64);
  return new Float32Array(bytes.buffer, bytes.byteOffset, Math.floor(bytes.byteLength / 4));
}
//=============================================================================
function retainChannel(
  id: number,
  name: string,
  channel: FigureSurfaceChannel,
  resources: FigureSurfaceResources,
  used: Set<string>
): FigureSurfaceChannel {
  const key = resourceKey(id, name, channel.revision);
  used.add(key);
  const fresh = floatValues(channel);
  if (fresh) {
    resources.set(key, fresh);
    return { ...channel, values: fresh, base64: undefined };
  }
  const held = resources.get(key);
  return held instanceof Float32Array ? { ...channel, values: held } : channel;
}
//=============================================================================
// Colormaps and face images: byte arrays kept under the name of what they are.
function retainBytes<T extends { revision: string; base64?: string; values?: Uint8Array }>(
  id: number,
  name: string,
  item: T,
  resources: FigureSurfaceResources,
  used: Set<string>
): T {
  const key = resourceKey(id, name, item.revision);
  used.add(key);
  const fresh = item.values ?? (item.base64 !== undefined ? base64Bytes(item.base64) : null);
  if (fresh) {
    resources.set(key, fresh);
    return { ...item, values: fresh, base64: undefined };
  }
  const held = resources.get(key);
  return held instanceof Uint8Array ? { ...item, values: held } : item;
}
//=============================================================================
// Fills each grid with the arrays this page already holds and drops the unused ones.
export function retainFigureSurfaceGrids(
  grids: FigureSurfaceGrid[],
  resources: FigureSurfaceResources
): FigureSurfaceGrid[] {
  const used = new Set<string>();
  const retained = grids.map((grid) => {
    const next: FigureSurfaceGrid = {
      ...grid,
      x: retainChannel(grid.id, 'x', grid.x, resources, used),
      y: retainChannel(grid.id, 'y', grid.y, resources, used),
      z: retainChannel(grid.id, 'z', grid.z, resources, used),
    };
    if (grid.color && grid.color !== 'z') {
      next.color = retainChannel(grid.id, 'color', grid.color, resources, used);
    }
    if (grid.colormap) {
      next.colormap = retainBytes(grid.id, 'colormap', grid.colormap, resources, used);
    }
    if (grid.texture) {
      next.texture = retainBytes(grid.id, 'texture', grid.texture, resources, used);
    }
    return next;
  });
  for (const key of resources.keys()) {
    if (!used.has(key)) resources.delete(key);
  }
  return retained;
}
//=============================================================================
// False when a grid names an array this page never received; the caller then reloads.
export function hasCompleteFigureSurfaceGrids(grids: FigureSurfaceGrid[] | undefined): boolean {
  return (grids ?? []).every(
    (grid) =>
      !!grid.x.values &&
      !!grid.y.values &&
      !!grid.z.values &&
      (!grid.color || grid.color === 'z' || !!grid.color.values) &&
      (!grid.colormap || !!grid.colormap.values) &&
      (!grid.texture || !!grid.texture.values)
  );
}
//=============================================================================
