//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { fileURLToPath } from 'url';
import path from 'path';
import { createRequire } from 'module';
//=============================================================================
const require = createRequire(import.meta.url);
let render: any;
beforeAll(async () => {
  (global as any).queueMathJaxTypeset = (global as any).queueMathJaxTypeset || (() => {});
  const createMod = await import('../../../dist/render/create-renderer.js');
  const templatesMod = await import('../../../dist/render/block/templates.js');
  render = { ...createMod, ...templatesMod };

  const libLoader = await import('../../../dist/app/library-loader.js');
  const discoveredManifests = libLoader.getDiscoveredManifests();
  const BUILTIN_DIRS = ['source', 'math', 'continuous', 'discrete', 'nonlinear', 'sink', 'utility'];

  for (const dir of BUILTIN_DIRS) {
    const manifestPath = path.resolve(
      path.join(process.cwd(), 'modules', 'nflow_blocks', 'libraries', dir, 'library.json')
    );
    const manifest = require(manifestPath);
    manifest._dir = dir;
    discoveredManifests.set(`builtin.${dir}`, manifest);
  }

  await Promise.all(BUILTIN_DIRS.map((dir) => libLoader.loadLibrary(`builtin.${dir}`)));
  render.refreshBlockTemplates();
});
//=============================================================================
function makeRendererSetup(stateOverride: any = {}) {
  const svg = document.createElementNS('http://www.w3.org/2000/svg', 'svg');
  svg.dataset.worldWidth = '800';
  svg.dataset.worldHeight = '600';
  Object.defineProperty(svg, 'clientWidth', { get: () => 800, configurable: true });
  Object.defineProperty(svg, 'clientHeight', { get: () => 600, configurable: true });

  const blockLayer = document.createElementNS('http://www.w3.org/2000/svg', 'g');
  const wireLayer = document.createElementNS('http://www.w3.org/2000/svg', 'g');
  const overlayLayer = document.createElementNS('http://www.w3.org/2000/svg', 'g');

  svg.appendChild(blockLayer);
  svg.appendChild(wireLayer);
  svg.appendChild(overlayLayer);
  document.body.appendChild(svg);

  const state = {
    blocks: new Map(),
    connections: [],
    nextId: 1,
    dirtyBlocks: new Set(),
    dirtyConnections: new Set(),
    selectedIds: new Set(),
    selectedConnections: new Set(),
    pendingPort: null,
    routingDirty: false,
    autoRoute: false,
    ...stateOverride,
  } as any;

  const renderer = render.createRenderer({
    svg,
    blockLayer,
    wireLayer,
    overlayLayer,
    state,
    onSelectBlock: () => {},
    onSelectConnection: () => {},
    onOpenSubsystem: () => {},
    onConnectionError: () => {},
  });

  return { svg, blockLayer, wireLayer, overlayLayer, state, renderer };
}
//=============================================================================
afterEach(() => {
  document.body.innerHTML = '';
});
//=============================================================================
// The editor numbers the ports of a level: an added Inport / Outport takes
// Port = max + 1, a deleted one closes the gap (the others keep their order),
// and a loaded block (given with its id) keeps the Port it has.
describe('Inport / Outport numbering', () => {
  const portOf = (block: any) => block.params.Port;

  test('an added port block takes the next Port of its type', () => {
    const { renderer } = makeRendererSetup();
    const in1 = renderer.createBlock('Inport', 0, 0);
    const in2 = renderer.createBlock('Inport', 0, 60);
    const out1 = renderer.createBlock('Outport', 200, 0);
    const in3 = renderer.createBlock('Inport', 0, 120);
    expect([portOf(in1), portOf(in2), portOf(in3)]).toEqual([1, 2, 3]);
    expect(portOf(out1)).toBe(1);
    // An Inport has one output and no input; an Outport the reverse.
    expect(in1.ports.filter((p: any) => p.type === 'out')).toHaveLength(1);
    expect(in1.ports.filter((p: any) => p.type === 'in')).toHaveLength(0);
    expect(out1.ports.filter((p: any) => p.type === 'in')).toHaveLength(1);
    expect(out1.ports.filter((p: any) => p.type === 'out')).toHaveLength(0);
  });

  test('a port block given with its id keeps its Port', () => {
    const { renderer } = makeRendererSetup();
    renderer.createBlock('Inport', 0, 0);
    const loaded = renderer.createBlock('Inport', 0, 60, { id: 'u7', params: { Port: 7 } });
    expect(portOf(loaded)).toBe(7);
  });

  test('deleting a port block renumbers the others 1..N in their order', () => {
    const { renderer, state } = makeRendererSetup();
    const a = renderer.createBlock('Inport', 0, 0);
    const b = renderer.createBlock('Inport', 0, 60);
    const c = renderer.createBlock('Inport', 0, 120);
    const out = renderer.createBlock('Outport', 200, 0);
    renderer.deleteBlock(a.id);
    expect(state.blocks.has(a.id)).toBe(false);
    expect([portOf(b), portOf(c)]).toEqual([1, 2]);
    expect(portOf(out)).toBe(1);
    // The shown number follows.
    const span = b.group.querySelector('.nf-port-formula .katex-target') as HTMLElement | null;
    if (span) expect(span.dataset.tex).toBe('1');
  });
});
//=============================================================================
export {};
//=============================================================================
