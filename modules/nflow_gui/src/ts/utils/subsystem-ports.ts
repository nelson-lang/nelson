//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The ports of a diagram level (the model root or the inside of a SubSystem)
// are its Inport and Outport blocks. Their order is their Port parameter (the
// blocks without one come after, by position: y, then x, then id), their name
// params.name, else the block id. A SubSystem shows the ports of its inner
// level, in that order.
//=============================================================================
import * as FieldNames from '../FieldNames.js';
//=============================================================================
export type Port = { id: string | number; name: string };
export type PortBlockType = typeof FieldNames.kInportType | typeof FieldNames.kOutportType;
export type LevelPorts = { inputs: Port[]; outputs: Port[] };
type Rec = Record<string, unknown>;
//=============================================================================
const toNum = (value: unknown): number => {
  const num = Number(value as unknown);
  return Number.isFinite(num) ? num : 0;
};
const isRecord = (value: unknown): value is Rec =>
  value !== null && typeof value === 'object' && !Array.isArray(value);
//=============================================================================
/** True for the Inport / Outport block types (the ports of a level). */
export function isPortBlockType(type: unknown): type is PortBlockType {
  return type === FieldNames.kInportType || type === FieldNames.kOutportType;
}
//=============================================================================
// The Port parameter sets the order of the ports, as in the engine; the
// position (y, then x) only orders the blocks without one, after the others.
const portRank = (value: unknown): number => {
  if (typeof value === 'number' && Number.isFinite(value)) return value;
  if (typeof value === 'string' && value.trim() !== '' && Number.isFinite(Number(value))) {
    return Number(value);
  }
  return Number.POSITIVE_INFINITY;
};
//=============================================================================
/** The port blocks of one type of a level, in port order. */
function sortedPortBlocks(blocks: unknown, type: PortBlockType): Rec[] {
  if (!Array.isArray(blocks)) return [];
  return (blocks as unknown[])
    .filter((b): b is Rec => isRecord(b) && b.type === type)
    .map((b, k) => ({ b, k }))
    .sort((u, v) => {
      const pu = portRank((u.b.params as Rec | undefined)?.[FieldNames.kPort]);
      const pv = portRank((v.b.params as Rec | undefined)?.[FieldNames.kPort]);
      if (pu !== pv) return pu < pv ? -1 : 1;
      const dy = toNum(u.b.y) - toNum(v.b.y);
      if (dy !== 0) return dy;
      const dx = toNum(u.b.x) - toNum(v.b.x);
      if (dx !== 0) return dx;
      const byId = String(u.b.id ?? '').localeCompare(String(v.b.id ?? ''));
      return byId !== 0 ? byId : u.k - v.k;
    })
    .map((e) => e.b);
}
//=============================================================================
/** The name of a port block: params.name, else its id. */
export function portBlockName(block: unknown): string {
  if (!isRecord(block)) return '';
  const name = (block.params as Rec | undefined)?.[FieldNames.kName];
  if (typeof name === 'string' && name.trim() !== '') return name;
  return String(block.id ?? '');
}
//=============================================================================
/** The ports (id, name) of one type of a level, in port order. */
export function collectPortBlocks(blocks: unknown, type: PortBlockType): Port[] {
  return sortedPortBlocks(blocks, type).map((b) => ({
    id: b.id as string | number,
    name: portBlockName(b),
  }));
}
//=============================================================================
/** The input and output ports of a level given as its blocks. */
export function levelPorts(blocks: unknown): LevelPorts {
  return {
    inputs: collectPortBlocks(blocks, FieldNames.kInportType),
    outputs: collectPortBlocks(blocks, FieldNames.kOutportType),
  };
}
//=============================================================================
/** The inner level of a SubSystem block: params.subsystem, else its first
 *  variant. Null when the block has no inner diagram yet. */
export function subsystemLevel(block: unknown): Rec | null {
  if (!isRecord(block)) return null;
  const params = block.params;
  if (!isRecord(params)) return null;
  const spec = params[FieldNames.kSubsystem];
  if (isRecord(spec) && Array.isArray(spec.blocks)) return spec;
  const variants = params.Variants;
  if (Array.isArray(variants)) {
    for (const choice of variants) {
      const inner = isRecord(choice) ? choice.subsystem : null;
      if (isRecord(inner) && Array.isArray(inner.blocks)) return inner;
    }
  }
  return null;
}
//=============================================================================
/** The ports a SubSystem block shows: those of its inner level (none when it
 *  has no inner diagram). */
export function subsystemPorts(block: unknown): LevelPorts {
  const level = subsystemLevel(block);
  return level ? levelPorts(level.blocks) : { inputs: [], outputs: [] };
}
//=============================================================================
/** Numbers the port blocks of one type 1..N (params.Port) in their current
 *  order: the order the level shows is kept and written down. */
export function renumberPortBlocks(blocks: unknown, type: PortBlockType): void {
  sortedPortBlocks(blocks, type).forEach((b, i) => {
    if (!isRecord(b.params)) b.params = {};
    (b.params as Rec)[FieldNames.kPort] = i + 1;
  });
}
//=============================================================================
/** The Port a new port block of `type` takes in a level: one past the
 *  largest Port of that type (1 in a level without one). */
export function nextPortNumber(blocks: unknown, type: PortBlockType): number {
  let max = 0;
  if (Array.isArray(blocks)) {
    for (const b of blocks as unknown[]) {
      if (!isRecord(b) || b.type !== type) continue;
      const rank = portRank((b.params as Rec | undefined)?.[FieldNames.kPort]);
      if (Number.isFinite(rank) && rank > max) max = Math.trunc(rank);
    }
  }
  return max + 1;
}
//=============================================================================
/** Moves a port block to position `target` (1-based, clamped) among the port
 *  blocks of its type in `blocks`, and numbers them all 1..N: what setting the
 *  Port of an Inport / Outport does to the other ports of its level. */
export function movePortBlock(blocks: unknown, block: unknown, target: unknown): void {
  if (!Array.isArray(blocks) || !isRecord(block) || !isPortBlockType(block.type)) return;
  const wanted = portRank(target);
  if (!Number.isFinite(wanted)) return;
  const others = sortedPortBlocks(
    (blocks as unknown[]).filter((b) => b !== block),
    block.type
  );
  const position = Math.min(Math.max(1, Math.trunc(wanted)), others.length + 1) - 1;
  others.splice(position, 0, block);
  others.forEach((b, i) => {
    if (!isRecord(b.params)) b.params = {};
    (b.params as Rec)[FieldNames.kPort] = i + 1;
  });
}
//=============================================================================
export function stabilizePortOrder(nextPorts: unknown, previousPorts: unknown): Port[] {
  const next = Array.isArray(nextPorts)
    ? (nextPorts as unknown[]).map((p) => {
        const pp = isRecord(p) ? p : ({} as Rec);
        return { id: pp.id as string | number, name: String(pp.name ?? pp.id ?? '') };
      })
    : [];
  const previous = Array.isArray(previousPorts) ? (previousPorts as unknown[]) : [];
  if (!next.length || !previous.length) return next;
  const nextMap = new Map(next.map((p) => [String(p.id), p]));
  const sameSet =
    next.length === previous.length && previous.every((p) => nextMap.has(String((p as Rec)?.id)));
  if (!sameSet) return next;
  const ordered: Port[] = [];
  previous.forEach((p) => {
    const match = nextMap.get(String((p as Rec)?.id));
    if (match) ordered.push(match);
  });
  return ordered.length === next.length ? ordered : next;
}
//=============================================================================
export function portsChanged(previousPorts: unknown, nextPorts: unknown): boolean {
  const prev = Array.isArray(previousPorts) ? (previousPorts as unknown[]) : [];
  const next = Array.isArray(nextPorts) ? (nextPorts as unknown[]) : [];
  if (prev.length !== next.length) return true;
  for (let i = 0; i < prev.length; i += 1) {
    const a = isRecord(prev[i]) ? (prev[i] as Rec) : ({} as Rec);
    const b = isRecord(next[i]) ? (next[i] as Rec) : ({} as Rec);
    if (String(a.id ?? '') !== String(b.id ?? '')) return true;
    if (String(a.name ?? '') !== String(b.name ?? '')) return true;
  }
  return false;
}
//=============================================================================
