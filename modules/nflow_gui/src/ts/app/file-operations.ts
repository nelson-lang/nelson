//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { state, deepClone } from './state.js';
import {
  rewriteConnectionsToPhysicalWires,
  blockPinInfoFromManifest,
  type EditorConnection,
  type BlockManifest,
  type PinInfoLookup,
} from '../libraries/acausal/acausal-export.js';
import { emitAppEvent } from './app-events.js';
import * as FieldNames from '../FieldNames.js';
//=============================================================================
let runtimeInput: HTMLInputElement | null = null;
export function setRuntimeInput(el: HTMLInputElement | null): void {
  runtimeInput = el;
}
// Runtime lives in the DOM input, not state; fall back to the live element so
// save never loses an edit when the module reference was not wired up.
// The format stores `runtime` as a number: a value that does not parse as a
// positive number falls back to the default stop time (10 s).
function readRuntimeValue(): number {
  const el =
    runtimeInput ||
    (typeof document !== 'undefined'
      ? (document.getElementById('runtimeInput') as HTMLInputElement | null)
      : null);
  const value = Number(el?.value);
  return Number.isFinite(value) && value > 0 ? value : 10;
}
//=============================================================================
export function sanitizeFilename(name: unknown): string {
  const base = String(name || 'nflow').trim() || 'nflow';
  return base.replace(/[^a-zA-Z0-9_-]+/g, '_');
}
//=============================================================================
export function sanitizeParamsForSave(params: unknown): unknown {
  if (!params || typeof params !== 'object') return params || {};
  const cleaned = { ...(params as Record<string, unknown>) } as Record<string, unknown>;
  // `_visible` is inspector UI state (expanded sections), not diagram data.
  try {
    if (cleaned._visible) delete cleaned._visible;
  } catch (e) {}
  return cleaned;
}
//=============================================================================
export function toJSON(data: unknown): string {
  try {
    return JSON.stringify(data, null, 2);
  } catch (_e) {
    return JSON.stringify(data);
  }
}
//=============================================================================
// Keys a loaded block or connection carried that the editor does not manage
// (`extraFields`, set by loadDiagram) are written back after the managed ones,
// which always win. A loaded `inputs` / `outputs` count is written with the
// block's current value, so an edited port count is not overwritten.
function appendExtraFields(
  out: Record<string, unknown>,
  source: Record<string, unknown>
): Record<string, unknown> {
  const extra = source.extraFields;
  if (!extra || typeof extra !== 'object' || Array.isArray(extra)) return out;
  for (const [key, value] of Object.entries(extra as Record<string, unknown>)) {
    if (key in out) continue;
    if ((key === 'inputs' || key === 'outputs') && Number.isFinite(Number(source[key]))) {
      out[key] = Number(source[key]);
    } else {
      out[key] = deepClone(value);
    }
  }
  return out;
}
//=============================================================================
export function serializeBlock(block: Record<string, unknown>): Record<string, unknown> {
  const out: Record<string, unknown> = {
    id: block.id,
    type: block.type,
    x: Math.round(Number(block.x) || 0),
    y: Math.round(Number(block.y) || 0),
    rotation: block.rotation || 0,
    params: sanitizeParamsForSave(block.params || {}),
  };
  return appendExtraFields(out, block);
}
//=============================================================================
export function serializeConnection(conn: Record<string, unknown>): Record<string, unknown> {
  const base: Record<string, unknown> = {
    from: conn.from,
    to: conn.to,
    fromIndex: conn.fromIndex ?? 0,
    toIndex: conn.toIndex ?? 0,
  };
  if (typeof conn.label === 'string' && conn.label.trim() !== '') base.label = conn.label;
  const offset = conn.labelOffset as { x?: unknown; y?: unknown } | undefined;
  if (offset && Number.isFinite(offset.x) && Number.isFinite(offset.y))
    base.labelOffset = { x: offset.x, y: offset.y };
  if (!Array.isArray(conn.points) || conn.points.length < 2) return appendExtraFields(base, conn);
  const points = (conn.points as Array<Record<string, unknown>>)
    .map((point) => {
      const x = Number(point?.x);
      const y = Number(point?.y);
      return point?.pin ? [x, y, 1] : [x, y];
    })
    .filter(([x, y]) => Number.isFinite(x as number) && Number.isFinite(y as number));
  return appendExtraFields(points.length < 2 ? base : { ...base, points }, conn);
}
//=============================================================================
export interface DiagramSerializationOptions {
  savedAt?: string;
  savedBy?: string;
}
//=============================================================================
export function serializeDiagram(
  s: typeof state,
  options: DiagramSerializationOptions = {}
): Record<string, unknown> {
  const blocks = Array.from(s.blocks.values()).map((block) =>
    serializeBlock(block as Record<string, unknown>)
  );

  const connections = (s.connections as Array<Record<string, unknown>>).map(serializeConnection);

  const createdAt = s.created || options.savedAt || new Date().toISOString();
  const lastSavedBy = options.savedAt ? (options.savedBy ?? s.author) : s.lastSavedBy;
  const lastSavedAt = options.savedAt ?? s.lastSavedAt;

  const out: Record<string, unknown> = {
    version: s.modelVersion || '1.0.0',
    format: NFLOW_FILE_FORMAT,
    metadata: {
      author: s.author || '',
      createdBy: s.createdBy || s.author || '',
      created: createdAt,
      lastSavedBy: lastSavedBy || '',
      lastSavedAt: lastSavedAt || '',
      tool: 'Nelson nflow',
    },
    license: s.license || '',
    comments: s.comments || 'Generated by nflow',
    name: s.diagramName || 'nflow',
    blocks,
    connections,
    variables: s.variablesText || '',
    runtime: readRuntimeValue(),
    startTime: Number.isFinite(Number(s.startTime)) ? Number(s.startTime) : 0,
    sampleTime: Number(s.sampleTime) > 0 ? Number(s.sampleTime) : 0.01,
    autoRoute: s.autoRoute,
    locked: Boolean(s.locked),
  };
  if (s.busTypes?.length) out.busTypes = deepClone(s.busTypes);

  // Only a non-default solver is written, so existing diagrams do not change.
  if (s.solver && s.solver !== 'discrete') {
    out.solver = s.solver;
    if (typeof s.relTol === 'number') out.relTol = s.relTol;
    if (typeof s.absTol === 'number') out.absTol = s.absTol;
    if (typeof s.maxStep === 'number' && s.maxStep > 0) out.maxStep = s.maxStep;
  }

  if (typeof s.realTime === 'boolean') {
    out.realTime = s.realTime;
  }

  // Only written when set, so existing diagrams do not change.
  if (typeof s.stopFcn === 'string' && s.stopFcn.trim()) {
    out.stopFcn = s.stopFcn;
  }

  try {
    if (s.canvasBackground && String(s.canvasBackground).trim()) {
      out.canvasBackground = String(s.canvasBackground).trim();
    }
  } catch (e) {}

  // A connection between two physical pins is an undirected node join: lift it
  // into the engine's `physicalWires` format (nflow_acausal_expand /
  // nflow_planar_expand). Physical pins live on the block instance (acausal +
  // physicalPins), set by the renderer. A purely causal diagram is unchanged.
  try {
    const byId = new Map<string, unknown>();
    for (const b of s.blocks.values()) {
      byId.set(String((b as Record<string, unknown>).id), b);
    }
    const lookup: PinInfoLookup = (blockId) =>
      blockPinInfoFromManifest(byId.get(blockId) as BlockManifest | undefined);
    const lifted = rewriteConnectionsToPhysicalWires(out.connections as EditorConnection[], lookup);
    if (lifted.physicalWires.length > 0) {
      out.connections = lifted.connections;
      out.physicalWires = lifted.physicalWires;
    }
  } catch (e) {}

  // Keys the editor does not manage come back as they were loaded; the managed
  // keys above always win.
  const extraMetadata = s.extraMetadata || {};
  const metadataOut = out.metadata as Record<string, unknown>;
  for (const [key, value] of Object.entries(extraMetadata)) {
    if (!(key in metadataOut)) metadataOut[key] = deepClone(value);
  }
  const extraRoot = s.extraRootFields || {};
  for (const [key, value] of Object.entries(extraRoot)) {
    if (!(key in out)) out[key] = deepClone(value);
  }

  return out as Record<string, unknown>;
}
//=============================================================================
export function serializeDiagramForSave(
  s: typeof state,
  savedAt = new Date().toISOString()
): Record<string, unknown> {
  return serializeDiagram(s, { savedAt, savedBy: s.currentUser || s.author || '' });
}
//=============================================================================
export function commitSerializedSaveMetadata(
  s: typeof state,
  diagram: Record<string, unknown>
): void {
  const metadata = diagram.metadata as Record<string, unknown> | undefined;
  if (!metadata) return;
  s.modelVersion = typeof diagram.version === 'string' ? diagram.version : '1.0.0';
  s.created = typeof metadata.created === 'string' ? metadata.created : s.created;
  s.lastSavedBy = typeof metadata.lastSavedBy === 'string' ? metadata.lastSavedBy : s.lastSavedBy;
  s.lastSavedAt = typeof metadata.lastSavedAt === 'string' ? metadata.lastSavedAt : s.lastSavedAt;
  emitAppEvent('nf-model-metadata-change');
}
//=============================================================================
export function commitSerializedSaveMetadataFromText(s: typeof state, content: string): void {
  try {
    const diagram = JSON.parse(content) as Record<string, unknown>;
    commitSerializedSaveMetadata(s, diagram);
  } catch (_e) {
    // Low-level save helpers also accept non-diagram content in tests and integrations.
  }
}
//=============================================================================
export function serializeNBlock(
  diagramData: Record<string, unknown>,
  inputs: Array<{ name: string }>,
  outputs: Array<{ name: string }>,
  mask?: unknown,
  extra?: {
    description?: string;
    author?: string;
    exposedParams?: Record<string, unknown>;
  }
): Record<string, unknown> {
  const createdDate = new Date().toISOString().slice(0, 10);
  const d = diagramData || {};
  const existingMeta = (d.metadata as Record<string, unknown> | undefined) || {};

  const out: Record<string, unknown> = {
    version: '1.0.0',
    format: 'nblock-2',
    name: d.name || 'subsystem',
    description: extra?.description ?? (d.description as string | undefined) ?? '',
    metadata: {
      author:
        extra?.author ??
        (existingMeta.author as string | undefined) ??
        (d.author as string | undefined) ??
        '',
      created: (existingMeta.created as string | undefined) ?? createdDate,
      tool: 'Nelson nflow',
    },
    inputs: Array.isArray(inputs) ? inputs : [],
    outputs: Array.isArray(outputs) ? outputs : [],
    params: extra?.exposedParams ?? (d.params as Record<string, unknown> | undefined) ?? {},
    blocks: Array.isArray(d.blocks) ? d.blocks : [],
    connections: Array.isArray(d.connections) ? d.connections : [],
  };

  // The mask of the block (params.mask of a SubSystem) lives at the root of
  // the block file, so a reusable block round-trips its mask; without one
  // (`mask` not an object) the block is not masked. When no mask is given, the
  // diagram's own root mask (a block file opened as a model) is kept.
  const maskSource = mask === undefined ? d[FieldNames.kMask] : mask;
  if (maskSource && typeof maskSource === 'object' && !Array.isArray(maskSource)) {
    out[FieldNames.kMask] = deepClone(maskSource);
  }

  if (Array.isArray(d.busTypes) && d.busTypes.length) out.busTypes = deepClone(d.busTypes);
  if (d.variables !== undefined && d.variables !== '') out.variables = d.variables;
  if (d.sampleTime !== undefined) out.sampleTime = d.sampleTime;
  if (d.canvasBackground && String(d.canvasBackground).trim()) {
    out.canvasBackground = String(d.canvasBackground).trim();
  }

  return out;
}
//=============================================================================
export function parseJSON(text: string): unknown {
  try {
    return JSON.parse(text);
  } catch (_e) {
    throw new Error('Invalid JSON');
  }
}
//=============================================================================
// Format generations. nflow-3 is the format of Nelson 2.0.0 and is frozen: a
// later generation reads it through a migration step. migrateDiagram is the
// single entry point, the editor twin of NFlow::migrateDiagram
// (modules/nflow_engine/src/cpp/NFlowFormatMigration.cpp): a document without
// `format` is an nflow-3 document, read as it is; the development formats
// (nflow-1, nflow-2, nblock-1) and any other value are refused. A block file
// keeps its own format name (nblock-2) and is read as it is.
export const NFLOW_FILE_FORMAT = 'nflow-3';
const BLOCK_FILE_FORMAT = 'nblock-2';
const RETIRED_FORMATS: readonly string[] = ['nflow-1', 'nflow-2', 'nblock-1'];
//=============================================================================
interface FormatMigrationStep {
  from: string;
  to: string;
  apply: (document: Record<string, unknown>) => void;
}
// The version table, oldest step first. Empty: nflow-3 is the first format
// generation NFlow reads. The next generation adds its nflow-3 -> nflow-4 step
// here, as the engine does.
const FORMAT_MIGRATION_STEPS: readonly FormatMigrationStep[] = [];
//=============================================================================
function unsupportedFormatError(format: string): Error {
  if (RETIRED_FORMATS.includes(format)) {
    return new Error(
      `Format '${format}' is no longer read: NFlow reads ${NFLOW_FILE_FORMAT} files.`
    );
  }
  return new Error(
    `Format '${format}' is not read by this version of NFlow, which reads ` +
      `${NFLOW_FILE_FORMAT} files; the file was probably written by a newer version.`
  );
}
//=============================================================================
/** Brings a loaded document to the current format, in place, or throws the
 *  error of a format NFlow does not read. */
export function migrateDiagram(data: unknown): void {
  if (!data || typeof data !== 'object' || Array.isArray(data)) return;
  const d = data as Record<string, unknown>;
  if (!Object.prototype.hasOwnProperty.call(d, 'format')) return;
  if (typeof d.format !== 'string') throw unsupportedFormatError(JSON.stringify(d.format));
  if (d.format === BLOCK_FILE_FORMAT) return;
  let format = d.format;
  while (format !== NFLOW_FILE_FORMAT) {
    const step = FORMAT_MIGRATION_STEPS.find((s) => s.from === format);
    if (!step) throw unsupportedFormatError(format);
    step.apply(d);
    format = step.to;
    d.format = format;
  }
}
//=============================================================================
export function parseDiagram(text: string, _filename?: string): unknown {
  const data = parseJSON(text);
  migrateDiagram(data);
  return data;
}
//=============================================================================
