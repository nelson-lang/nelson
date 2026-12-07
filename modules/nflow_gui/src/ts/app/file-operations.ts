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
function readRuntimeValue(): string {
  const el =
    runtimeInput ||
    (typeof document !== 'undefined'
      ? (document.getElementById('runtimeInput') as HTMLInputElement | null)
      : null);
  return el?.value || '10';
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
export function serializeBlock(block: Record<string, unknown>): Record<string, unknown> {
  return {
    id: block.id,
    type: block.type,
    x: Math.round(Number(block.x) || 0),
    y: Math.round(Number(block.y) || 0),
    rotation: block.rotation || 0,
    params: sanitizeParamsForSave(block.params || {}),
  };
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
  if (!Array.isArray(conn.points) || conn.points.length < 2) return base;
  const points = (conn.points as Array<Record<string, unknown>>)
    .map((point) => {
      const x = Number(point?.x);
      const y = Number(point?.y);
      return point?.pin ? [x, y, 1] : [x, y];
    })
    .filter(([x, y]) => Number.isFinite(x as number) && Number.isFinite(y as number));
  return points.length < 2 ? base : { ...base, points };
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
  const lastSavedBy = options.savedAt ? options.savedBy ?? s.author : s.lastSavedBy;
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
    sampleTime: s.sampleTime || 0.01,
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
  masked?: boolean,
  extra?: {
    description?: string;
    author?: string;
    exposedParams?: Record<string, unknown>;
    maskParameters?: Record<string, unknown>;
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
    masked: Boolean(masked),
    inputs: Array.isArray(inputs) ? inputs : [],
    outputs: Array.isArray(outputs) ? outputs : [],
    params: extra?.exposedParams ?? (d.params as Record<string, unknown> | undefined) ?? {},
    blocks: Array.isArray(d.blocks) ? d.blocks : [],
    connections: Array.isArray(d.connections) ? d.connections : [],
  };

  // Mask parameters travel with the block so its parameter set round-trips.
  const maskParameters =
    extra?.maskParameters ?? (d.maskParameters as Record<string, unknown> | undefined);
  if (maskParameters && typeof maskParameters === 'object' && Object.keys(maskParameters).length) {
    out.maskParameters = maskParameters;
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
// Format generations this build reads. A missing `format` field means a file
// predating the identifier and is read as nflow-2. Migration of older
// generations dispatches here, keyed on the `format` value.
// nflow-2 files take the defaults of the keys nflow-3 adds, the Frequency of a
// sine block goes from Hz to rad/s and a signalGenerator gets Units "Hertz";
// they are saved as nflow-3.
export const NFLOW_FILE_FORMAT = 'nflow-3';
const KNOWN_DIAGRAM_FORMATS = ['nflow-2', 'nflow-3', 'nblock-2'];
//=============================================================================
// nflow-2 sine Frequency (Hz) to nflow-3 (rad/s), at every subsystem level: a
// number is multiplied by 2*pi, an expression f becomes "2*pi*(f)".
function migrateSineFrequency(diagram: unknown): void {
  if (!diagram || typeof diagram !== 'object') return;
  const blocks = (diagram as { blocks?: unknown }).blocks;
  if (!Array.isArray(blocks)) return;
  for (const block of blocks) {
    if (!block || typeof block !== 'object') continue;
    const b = block as { type?: unknown; params?: Record<string, unknown> };
    const params = b.params;
    if (!params || typeof params !== 'object') continue;
    if (b.type === 'sine' && FieldNames.kFreq in params) {
      const f = params[FieldNames.kFreq];
      if (typeof f === 'number') {
        params[FieldNames.kFreq] = 2 * Math.PI * f;
      } else if (typeof f === 'string' && f.trim() !== '') {
        params[FieldNames.kFreq] = `2*pi*(${f})`;
      }
    }
    // A Signal Generator gives its Frequency in Hz in nflow-2: nflow-3 keeps the
    // value and states the unit (Units, "rad/sec" by default).
    if (b.type === 'signalGenerator' && !('Units' in params)) params.Units = 'Hertz';
    migrateSineFrequency(params.subsystem);
    const variants = params.Variants;
    if (Array.isArray(variants)) {
      for (const choice of variants) {
        if (choice && typeof choice === 'object') {
          migrateSineFrequency((choice as { subsystem?: unknown }).subsystem);
        }
      }
    }
  }
}
//=============================================================================
// Migrates an nflow-2 diagram (or one without `format`) to nflow-3 in place;
// an explicit "nflow-2" format becomes "nflow-3".
export function migrateLegacyDiagram(data: unknown): void {
  if (!data || typeof data !== 'object' || Array.isArray(data)) return;
  const d = data as Record<string, unknown>;
  if (d.format !== undefined && d.format !== '' && d.format !== 'nflow-2') return;
  migrateSineFrequency(d);
  if (d.format === 'nflow-2') d.format = NFLOW_FILE_FORMAT;
}
export function parseDiagram(text: string, _filename?: string): unknown {
  const data = parseJSON(text);
  const format =
    data && typeof data === 'object' ? (data as { format?: unknown }).format : undefined;
  // The pre-2 layout names block parameters differently and cannot be loaded.
  if (format === 'nflow-1' || format === 'nblock-1') {
    throw new Error(
      `Unsupported file format "${String(format)}". This file uses the legacy nflow-1 ` +
        `parameter layout; only nflow-2 and nflow-3 files are supported.`
    );
  }
  if (typeof format === 'string' && format !== '' && !KNOWN_DIAGRAM_FORMATS.includes(format)) {
    throw new Error(
      `Unsupported file format "${format}". This file was probably created by a newer ` +
        `version of nflow; this version reads formats up to "nflow-3".`
    );
  }
  migrateLegacyDiagram(data);
  return data;
}
//=============================================================================
