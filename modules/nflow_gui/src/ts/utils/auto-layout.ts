//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
//
// Layered ("Sugiyama") auto-layout for causal signal-flow diagrams.
//
// A left-to-right flow layout produced by the classic four-stage pipeline:
//   1. cycle breaking      - set sources and sinks aside, then open each loop left
//                            at its last block id, so the graph is acyclic for layering;
//   2. layer assignment    - columns giving the edges the shortest total span: a
//                            source sits next to its consumer, a sink next to its producer;
//   3. ordering            - median heuristic + adjacent-transpose sweeps that
//                            minimise wire crossings, with virtual (dummy) nodes
//                            standing in for edges that span several columns; run
//                            from two starting orders, the second result being
//                            kept when it is clearly better;
//   4. coordinate assignment - a priority method that pulls each block toward the
//                            median of its neighbours (dummies get top priority),
//                            straightening long edges while keeping a minimum gap.
//
// Pure geometry: no DOM, no renderer, no state. `computeAutoLayout` takes the
// block sizes and the connection list and returns new top-left positions. The
// caller (the "Auto-arrange" command, or a headless regeneration script) applies
// them. Disconnected components are laid out independently and stacked; isolated
// blocks (dashboards, unconnected widgets) are packed into a tidy grid instead of
// a degenerate single column.
//=============================================================================
import { GRID_SIZE } from './geometry.js';
//=============================================================================
/** Minimal block description required by the layout. */
export type LayoutNode = {
  id: string;
  width: number;
  height: number;
};
//=============================================================================
/** A directed connection between two blocks (ports are ignored for layering). */
export type LayoutEdge = {
  from: string;
  to: string;
};
//=============================================================================
export type LayoutOptions = {
  /** Snap grid; every returned coordinate is a multiple of this. */
  gridSize?: number;
  /** Horizontal gap between one column's right edge and the next column. */
  layerGap?: number;
  /** Minimum vertical gap between two blocks stacked in the same column. */
  nodeGap?: number;
  /** Top-left margin of the whole drawing. */
  marginX?: number;
  marginY?: number;
  /** Vertical gap between two independent connected components. */
  componentGap?: number;
  /** Ordering-refinement sweeps (crossing minimisation). */
  maxSweeps?: number;
  /** Also run the sweeps from a depth-first starting order and keep that result
   *  when it at least halves the crossings reached from the input order. */
  depthFirstStart?: boolean;
  /** Coordinate-assignment relaxation rounds (edge straightening). */
  coordPasses?: number;
  /** Pull pure sinks (scopes, label taps, terminators) into the last column.
   *  Off by default: a sink stays next to its producer, which keeps its wire
   *  short and out of the way of the other columns. */
  alignSinksRight?: boolean;
};
//=============================================================================
export type LayoutPositions = Map<string, { x: number; y: number }>;
const DEFAULTS = {
  gridSize: GRID_SIZE,
  layerGap: 80,
  nodeGap: 40,
  marginX: 60,
  marginY: 60,
  componentGap: 80,
  maxSweeps: 8,
  depthFirstStart: true,
  coordPasses: 6,
  alignSinksRight: false,
};
//=============================================================================
type Vertex = {
  id: string; // block id, or a synthetic id for a dummy
  dummy: boolean;
  width: number;
  height: number;
  layer: number;
  center: number; // y of the vertical centre (assigned in stage 4)
  up: number[]; // vertex indices in the previous layer (predecessors, drawn side)
  down: number[]; // vertex indices in the next layer (successors)
};
/** Neighbour lists of all vertices packed in one array: those of vertex `v` go
 *  from `list[start[v]]` to `list[start[v + 1] - 1]`. */
type Adjacency = { start: Int32Array; list: Int32Array };
/** Links of the acyclic graph, tail to head, and the links touching each block. */
type Links = { tail: Int32Array; head: Int32Array; at: Adjacency };
/** Tree of links spanning one column, rooted at block 0 and listed in preorder. */
type LinkTree = {
  inTree: Uint8Array; // one flag per link
  order: Int32Array; // blocks in preorder
  rank: Int32Array; // place of a block in `order`
  end: Int32Array; // place of the last block under it
  parentLink: Int32Array; // link from a block to its parent
  net: Int32Array; // links leaving minus links entering, summed under a block
};
/** Working state of the ordering stage. Its sweeps read the places and the
 *  neighbours a great many times on large diagrams, hence the flat arrays. */
type Ordering = {
  layers: number[][];
  order: Int32Array; // place of each vertex in its layer
  up: Adjacency; // neighbours in the previous layer
  down: Adjacency; // neighbours in the next layer
  median: Float64Array; // scratch of medianSort, one slot per vertex
};
/**
 * Compute new top-left positions for every block. Blocks absent from `nodes`
 * are ignored; edges referencing unknown blocks are dropped. The result is
 * deterministic: identical inputs (including id order) yield identical output.
 */
export function computeAutoLayout(
  nodes: LayoutNode[],
  edges: LayoutEdge[],
  options: LayoutOptions = {}
): LayoutPositions {
  const opt = { ...DEFAULTS, ...options };
  const positions: LayoutPositions = new Map();
  if (!nodes.length) return positions;

  const nodeById = new Map<string, LayoutNode>();
  for (const n of nodes) nodeById.set(n.id, n);

  // Keep only edges whose endpoints both exist and are not self-loops; collapse
  // parallel edges (they do not change the layered structure).
  const edgeSet = new Set<string>();
  const cleanEdges: LayoutEdge[] = [];
  for (const e of edges) {
    if (!nodeById.has(e.from) || !nodeById.has(e.to) || e.from === e.to) continue;
    const key = `${e.from}${e.to}`;
    if (edgeSet.has(key)) continue;
    edgeSet.add(key);
    cleanEdges.push({ from: e.from, to: e.to });
  }

  const components = connectedComponents(nodes, cleanEdges);

  const laidOut: Array<{ pos: LayoutPositions; width: number; height: number }> = [];
  const singletons: LayoutNode[] = [];
  for (const comp of components) {
    if (comp.length === 1) {
      singletons.push(nodeById.get(comp[0])!);
      continue;
    }
    const compNodes = comp.map((id) => nodeById.get(id)!);
    const compEdges = cleanEdges.filter((e) => comp.includes(e.from));
    laidOut.push(layoutComponent(compNodes, compEdges, opt));
  }

  laidOut.sort((a, b) => b.pos.size - a.pos.size);

  let cursorY = opt.marginY;
  for (const block of laidOut) {
    for (const [id, p] of block.pos) positions.set(id, { x: p.x, y: p.y + cursorY });
    cursorY += block.height + opt.componentGap;
  }

  if (singletons.length) {
    layoutSingletonGrid(singletons, opt, cursorY, positions);
  }

  const heights = new Map<string, number>();
  for (const n of nodes) heights.set(n.id, n.height);
  finalizeToGrid(positions, opt, heights);
  return positions;
}
//=============================================================================
function connectedComponents(nodes: LayoutNode[], edges: LayoutEdge[]): string[][] {
  const adj = new Map<string, Set<string>>();
  for (const n of nodes) adj.set(n.id, new Set());
  for (const e of edges) {
    adj.get(e.from)!.add(e.to);
    adj.get(e.to)!.add(e.from);
  }
  const seen = new Set<string>();
  const comps: string[][] = [];
  for (const n of nodes) {
    if (seen.has(n.id)) continue;
    const stack = [n.id];
    const comp: string[] = [];
    seen.add(n.id);
    while (stack.length) {
      const v = stack.pop()!;
      comp.push(v);
      for (const w of adj.get(v)!) {
        if (!seen.has(w)) {
          seen.add(w);
          stack.push(w);
        }
      }
    }
    comp.sort(); // id order, which also decides where loops are opened
    comps.push(comp);
  }
  return comps;
}
//=============================================================================
function layoutComponent(
  nodes: LayoutNode[],
  edges: LayoutEdge[],
  opt: Required<LayoutOptions>
): { pos: LayoutPositions; width: number; height: number } {
  const index = new Map<string, number>();
  nodes.forEach((n, i) => index.set(n.id, i));

  const out: number[][] = nodes.map(() => []);
  const inc: number[][] = nodes.map(() => []);
  for (const e of edges) {
    const u = index.get(e.from)!;
    const v = index.get(e.to)!;
    out[u].push(v);
    inc[v].push(u);
  }

  // Stage 1: break cycles. `reversed[u]` lists the successors of u whose edge is flipped.
  const reversed = breakCycles(out, inc);
  const forward: number[][] = nodes.map(() => []);
  for (let u = 0; u < nodes.length; u += 1) {
    for (const v of out[u]) {
      if (reversed[u].has(v)) forward[v].push(u);
      else forward[u].push(v);
    }
  }

  // Stage 2: columns with the shortest links on the acyclic `forward` graph.
  const layer = shortestLayers(forward);
  // On request, group pure sinks (scopes, label taps, terminators) in the last
  // column. Each wire to a moved sink then crosses every column in between.
  if (opt.alignSinksRight) {
    const maxL = Math.max(...layer);
    for (let v = 0; v < nodes.length; v += 1) {
      if (forward[v].length === 0 && layer[v] < maxL) layer[v] = maxL;
    }
  }
  const layerCount = Math.max(...layer) + 1;

  const built = buildVertices(nodes, forward, layer, layerCount);

  // Stage 3: ordering (crossing minimisation).
  orderLayers(built.layers, built.vertices, opt.maxSweeps, opt.depthFirstStart);

  // Stage 4: coordinate assignment.
  assignCoordinates(built.layers, built.vertices, opt);

  // Column X positions: left-aligned columns, gap between right edge and next.
  const colX: number[] = new Array(built.layers.length).fill(0);
  let x = 0;
  for (let l = 0; l < built.layers.length; l += 1) {
    colX[l] = x;
    let maxW = 0;
    for (const vi of built.layers[l]) maxW = Math.max(maxW, built.vertices[vi].width);
    x += maxW + opt.layerGap;
  }

  const pos: LayoutPositions = new Map();
  let minX = Infinity;
  let minY = Infinity;
  let maxX = -Infinity;
  let maxY = -Infinity;
  for (const v of built.vertices) {
    if (v.dummy) continue;
    const px = colX[v.layer];
    const py = v.center - v.height / 2;
    pos.set(v.id, { x: px, y: py });
    minX = Math.min(minX, px);
    minY = Math.min(minY, py);
    maxX = Math.max(maxX, px + v.width);
    maxY = Math.max(maxY, py + v.height);
  }
  for (const [id, p] of pos) pos.set(id, { x: p.x - minX, y: p.y - minY });
  return { pos, width: maxX - minX, height: maxY - minY };
}
//=============================================================================
/** Sets aside in turn the blocks with no input left, then those with no output left.
 *  Each loop that remains is opened at its last block in id order: the links still entering it flip. */
function breakCycles(out: number[][], inc: number[][]): Array<Set<number>> {
  const n = out.length;
  const reversed: Array<Set<number>> = Array.from({ length: n }, () => new Set<number>());
  const inLeft = inc.map((list) => list.length);
  const outLeft = out.map((list) => list.length);
  const placed = new Uint8Array(n);
  const ready: number[] = [];
  for (let u = 0; u < n; u += 1) if (inLeft[u] === 0 || outLeft[u] === 0) ready.push(u);
  const place = (u: number) => {
    placed[u] = 1;
    for (const v of out[u]) {
      inLeft[v] -= 1;
      if (inLeft[v] === 0 && !placed[v]) ready.push(v);
    }
    for (const w of inc[u]) {
      outLeft[w] -= 1;
      if (outLeft[w] === 0 && !placed[w]) ready.push(w);
    }
  };
  let start = n - 1;
  for (;;) {
    while (ready.length) {
      const u = ready.pop()!;
      if (!placed[u]) place(u);
    }
    while (start >= 0 && placed[start]) start -= 1;
    if (start < 0) return reversed;
    for (const w of inc[start]) if (!placed[w]) reversed[w].add(start);
    place(start);
  }
}
//=============================================================================
/** Columns giving the links the shortest total span, each link going at least one
 *  column right: network simplex started from the longest-path columns. */
function shortestLayers(forward: number[][]): number[] {
  const n = forward.length;
  const layer = longestPathLayers(n, forward);
  if (n < 3) return layer;
  const links = packLinks(forward);
  const inTree = tightTree(layer, links);
  if (inTree) shortenLinks(layer, links, inTree);
  const lowest = Math.min(...layer);
  for (let u = 0; u < n; u += 1) layer[u] -= lowest;
  return layer;
}
//=============================================================================
function packLinks(forward: number[][]): Links {
  const tail: number[] = [];
  const head: number[] = [];
  const touching: number[][] = forward.map(() => []);
  for (let u = 0; u < forward.length; u += 1) {
    for (const v of forward[u]) {
      touching[u].push(tail.length);
      touching[v].push(tail.length);
      tail.push(u);
      head.push(v);
    }
  }
  return { tail: Int32Array.from(tail), head: Int32Array.from(head), at: packNeighbours(touching) };
}
/** Gathers every block, from block 0, in a tree of links spanning one column: when
 *  the tree cannot grow, what it holds shifts to close the smallest gap around it. */
function tightTree(layer: number[], links: Links): Uint8Array | null {
  const { tail, head, at } = links;
  const inTree = new Uint8Array(tail.length);
  const held = new Uint8Array(layer.length);
  const members: number[] = [];
  const grow = (from: number) => {
    const stack = [from];
    held[from] = 1;
    members.push(from);
    while (stack.length) {
      const u = stack.pop()!;
      for (let k = at.start[u]; k < at.start[u + 1]; k += 1) {
        const e = at.list[k];
        const w = tail[e] === u ? head[e] : tail[e];
        if (held[w] || layer[head[e]] - layer[tail[e]] !== 1) continue;
        held[w] = 1;
        inTree[e] = 1;
        members.push(w);
        stack.push(w);
      }
    }
  };
  grow(0);
  while (members.length < layer.length) {
    let closest = -1;
    let gap = Infinity;
    for (let e = 0; e < tail.length; e += 1) {
      if (held[tail[e]] === held[head[e]]) continue;
      const g = layer[head[e]] - layer[tail[e]] - 1;
      if (g < gap) {
        gap = g;
        closest = e;
      }
    }
    if (closest < 0) return null; // blocks not all linked: keep the columns as they are
    const outward = held[tail[closest]] === 1;
    if (gap > 0) for (const u of members) layer[u] += outward ? gap : -gap;
    inTree[closest] = 1;
    grow(outward ? head[closest] : tail[closest]);
  }
  return inTree;
}
/** Swaps tree links while that shortens the total span. A swap may close no gap,
 *  so the rounds are bounded. */
function shortenLinks(layer: number[], links: Links, inTree: Uint8Array): void {
  const n = layer.length;
  const excess = new Int32Array(n); // links leaving a block minus links entering it
  for (let e = 0; e < links.tail.length; e += 1) {
    excess[links.tail[e]] += 1;
    excess[links.head[e]] -= 1;
  }
  const tree: LinkTree = {
    inTree,
    order: new Int32Array(n),
    rank: new Int32Array(n),
    end: new Int32Array(n),
    parentLink: new Int32Array(n),
    net: new Int32Array(n),
  };
  for (let round = 2 * n + 16; round > 0; round -= 1) {
    rootTree(links, tree);
    const below = weakLink(links, tree, excess);
    if (below < 0 || !swapLink(layer, links, tree, below)) return;
  }
}
/** Lists the tree in preorder from block 0. */
function rootTree(links: Links, tree: LinkTree): void {
  const { tail, head, at } = links;
  const { inTree, order, rank, end, parentLink } = tree;
  const n = order.length;
  const next = at.start.slice(0, n); // next link to try, per block
  const path = new Int32Array(n); // blocks from the root down to the current one
  rank.fill(-1);
  rank[0] = 0;
  order[0] = 0;
  let count = 1;
  let depth = 1;
  while (depth > 0) {
    const u = path[depth - 1];
    let child = -1;
    while (child < 0 && next[u] < at.start[u + 1]) {
      const e = at.list[next[u]];
      next[u] += 1;
      const w = tail[e] === u ? head[e] : tail[e];
      if (inTree[e] && rank[w] < 0) {
        parentLink[w] = e;
        child = w;
      }
    }
    if (child < 0) {
      end[u] = count - 1;
      depth -= 1;
    } else {
      rank[child] = count;
      order[count] = child;
      count += 1;
      path[depth] = child;
      depth += 1;
    }
  }
}
/** First block whose link to its parent joins two parts that more links pull
 *  together than hold apart; -1 when no swap can shorten the total span. */
function weakLink(links: Links, tree: LinkTree, excess: Int32Array): number {
  const { tail, head } = links;
  const { order, parentLink, net } = tree;
  net.set(excess);
  for (let k = order.length - 1; k > 0; k -= 1) {
    const c = order[k];
    const e = parentLink[c];
    net[tail[e] === c ? head[e] : tail[e]] += net[c];
  }
  for (let k = 1; k < order.length; k += 1) {
    const c = order[k];
    if ((tail[parentLink[c]] === c ? net[c] : -net[c]) < 0) return c;
  }
  return -1;
}
/** Replaces the link from `below` to its parent by the closest link pulling the two
 *  parts together, shifting the part under `below` to close that gap. */
function swapLink(layer: number[], links: Links, tree: LinkTree, below: number): boolean {
  const { tail, head } = links;
  const { inTree, order, rank, end, parentLink } = tree;
  const lo = rank[below];
  const hi = end[below];
  const tailBelow = tail[parentLink[below]] === below;
  let closest = -1;
  let gap = Infinity;
  for (let e = 0; e < tail.length; e += 1) {
    if (inTree[e]) continue;
    // A link running against the removed one: one end under `below`, the other not.
    const inner = rank[tailBelow ? head[e] : tail[e]];
    const outer = rank[tailBelow ? tail[e] : head[e]];
    if (inner < lo || inner > hi || (outer >= lo && outer <= hi)) continue;
    const g = layer[head[e]] - layer[tail[e]] - 1;
    if (g < gap) {
      gap = g;
      closest = e;
    }
  }
  if (closest < 0) return false;
  inTree[parentLink[below]] = 0;
  inTree[closest] = 1;
  if (gap > 0) for (let k = lo; k <= hi; k += 1) layer[order[k]] += tailBelow ? -gap : gap;
  return true;
}
//=============================================================================
function longestPathLayers(n: number, forward: number[][]): number[] {
  const inc: number[][] = Array.from({ length: n }, () => []);
  for (let u = 0; u < n; u += 1) for (const v of forward[u]) inc[v].push(u);
  const layer = new Array(n).fill(0);
  // Kahn topological order, then relax layer = max(pred)+1.
  const indeg = inc.map((l) => l.length);
  const queue: number[] = [];
  for (let i = 0; i < n; i += 1) if (indeg[i] === 0) queue.push(i);
  queue.sort((a, b) => a - b);
  const topo: number[] = [];
  while (queue.length) {
    const u = queue.shift()!;
    topo.push(u);
    for (const v of forward[u]) {
      indeg[v] -= 1;
      if (indeg[v] === 0) queue.push(v);
    }
  }
  for (const u of topo) {
    for (const v of forward[u]) {
      if (layer[u] + 1 > layer[v]) layer[v] = layer[u] + 1;
    }
  }
  return layer;
}
//=============================================================================
function buildVertices(
  nodes: LayoutNode[],
  forward: number[][],
  layer: number[],
  layerCount: number
): { vertices: Vertex[]; layers: number[][] } {
  const vertices: Vertex[] = nodes.map((nd, i) => ({
    id: nd.id,
    dummy: false,
    width: nd.width,
    height: nd.height,
    layer: layer[i],
    center: 0,
    up: [],
    down: [],
  }));

  let dummyCounter = 0;
  const link = (a: number, b: number) => {
    // a is in layer L, b in layer L+1.
    vertices[a].down.push(b);
    vertices[b].up.push(a);
  };
  for (let u = 0; u < nodes.length; u += 1) {
    for (const v of forward[u]) {
      const lu = layer[u];
      const lv = layer[v];
      if (lv <= lu) {
        // Should not happen for forward edges, but guard against it.
        link(u, v);
        continue;
      }
      if (lv - lu === 1) {
        link(u, v);
        continue;
      }
      // Insert a dummy chain u -> d(lu+1) -> ... -> d(lv-1) -> v.
      let prev = u;
      for (let l = lu + 1; l < lv; l += 1) {
        const d: Vertex = {
          id: `__dummy_${dummyCounter++}`,
          dummy: true,
          width: 0,
          height: 0,
          layer: l,
          center: 0,
          up: [],
          down: [],
        };
        const di = vertices.length;
        vertices.push(d);
        link(prev, di);
        prev = di;
      }
      link(prev, v);
    }
  }

  const layers: number[][] = Array.from({ length: layerCount }, () => []);
  vertices.forEach((v, i) => layers[v.layer].push(i));
  return { vertices, layers };
}
//=============================================================================
/** The sweeps stop at an order that depends on the one they start from, so two
 *  starts are tried: the input order, then a depth-first order. The crossing count
 *  knows neither the ports nor the wire router, so a small gain may not show in the
 *  drawing: the second order is kept only when it at least halves the crossings. */
function orderLayers(
  layers: number[][],
  vertices: Vertex[],
  maxSweeps: number,
  depthFirstStart: boolean
): void {
  const state: Ordering = {
    layers,
    order: new Int32Array(vertices.length),
    up: packNeighbours(vertices.map((v) => v.up)),
    down: packNeighbours(vertices.map((v) => v.down)),
    median: new Float64Array(vertices.length),
  };
  const input = layers.map((l) => l.slice());
  const crossings = sweepLayers(state, maxSweeps);
  if (!depthFirstStart || crossings === 0) return;

  const kept = layers.map((l) => l.slice());
  depthFirstOrder(input, layers, vertices);
  if (2 * sweepLayers(state, maxSweeps) <= crossings) return;
  for (let l = 0; l < layers.length; l += 1) layers[l] = kept[l];
}
//=============================================================================
function packNeighbours(lists: number[][]): Adjacency {
  const start = new Int32Array(lists.length + 1);
  for (let v = 0; v < lists.length; v += 1) start[v + 1] = start[v] + lists[v].length;
  const list = new Int32Array(start[lists.length]);
  for (let v = 0; v < lists.length; v += 1) list.set(lists[v], start[v]);
  return { start, list };
}
//=============================================================================
function syncOrder(state: Ordering): void {
  for (const lay of state.layers) {
    for (let k = 0; k < lay.length; k += 1) state.order[lay[k]] = k;
  }
}
/** Places, each in its own layer, of the neighbours of vertex `vi`. */
function neighbourPlaces(adj: Adjacency, vi: number, order: Int32Array): number[] {
  const places: number[] = [];
  for (let n = adj.start[vi]; n < adj.start[vi + 1]; n += 1) places.push(order[adj.list[n]]);
  return places;
}
/** Starting order by depth-first visit from the first layer: a vertex takes the
 *  next free place of its layer when it is first reached, so the vertices of one
 *  branch start next to each other. Fills `layers` from the `input` order. */
function depthFirstOrder(input: number[][], layers: number[][], vertices: Vertex[]): void {
  const seen = new Uint8Array(vertices.length);
  for (let l = 0; l < layers.length; l += 1) layers[l] = [];
  for (const lay of input) {
    for (const start of lay) {
      if (seen[start]) continue;
      const stack = [start];
      while (stack.length) {
        const vi = stack.pop()!;
        if (seen[vi]) continue;
        seen[vi] = 1;
        layers[vertices[vi].layer].push(vi);
        const down = vertices[vi].down;
        for (let k = down.length - 1; k >= 0; k -= 1) {
          if (!seen[down[k]]) stack.push(down[k]);
        }
      }
    }
  }
}
/** Median and adjacent-transpose sweeps from the current order of the layers;
 *  leaves the best order met in the layers and returns its number of crossings. */
function sweepLayers(state: Ordering, maxSweeps: number): number {
  const layers = state.layers;
  syncOrder(state);

  let best = layers.map((l) => l.slice());
  let bestCrossings = totalCrossings(state);

  for (let sweep = 0; sweep < maxSweeps; sweep += 1) {
    const downward = sweep % 2 === 0;
    if (downward) {
      for (let l = 1; l < layers.length; l += 1) medianSort(state, l, true);
    } else {
      for (let l = layers.length - 2; l >= 0; l -= 1) medianSort(state, l, false);
    }
    syncOrder(state);
    transpose(state);
    const crossings = totalCrossings(state);
    if (crossings < bestCrossings) {
      bestCrossings = crossings;
      best = layers.map((l) => l.slice());
      if (crossings === 0) break;
    }
  }

  for (let l = 0; l < layers.length; l += 1) layers[l] = best[l];
  return bestCrossings;
}
/** Sort one layer by the median position of its neighbours in the adjacent
 *  layer (`useUp` = look at predecessors, else successors). Nodes with no
 *  neighbour keep their relative position (a stable fixed-point). */
function medianSort(state: Ordering, l: number, useUp: boolean): void {
  const lay = state.layers[l];
  const adj = useUp ? state.up : state.down;
  const median = state.median;
  // Keep fixed nodes (median < 0) in place; sort the rest by their median.
  const result: number[] = new Array(lay.length).fill(-1);
  const movable: number[] = [];
  lay.forEach((vi, k) => {
    median[vi] = medianOf(neighbourPlaces(adj, vi, state.order));
    if (median[vi] < 0) result[k] = vi;
    else movable.push(vi);
  });
  movable.sort((a, b) => {
    const d = median[a] - median[b];
    return d !== 0 ? d : a - b;
  });
  let mi = 0;
  for (let k = 0; k < result.length; k += 1) {
    if (result[k] === -1) result[k] = movable[mi++];
  }
  state.layers[l] = result;
}
//=============================================================================
/** Median of `values`, which it sorts; -1 when there is none. */
function medianOf(values: number[]): number {
  if (!values.length) return -1;
  const s = values.sort((a, b) => a - b);
  const m = Math.floor(s.length / 2);
  if (s.length % 2 === 1) return s[m];
  if (s.length === 2) return (s[0] + s[1]) / 2;
  // Weighted median (Sugiyama): bias toward the denser side.
  const left = s[m - 1] - s[0];
  const right = s[s.length - 1] - s[m];
  if (left + right === 0) return (s[m - 1] + s[m]) / 2;
  return (s[m - 1] * right + s[m] * left) / (left + right);
}
/** Adjacent-transpose: repeatedly swap neighbours in a layer while it strictly
 *  reduces the number of crossings with both adjacent layers. A swap only changes
 *  the crossings between the edges of the two swapped vertices, so only those are
 *  counted. Expects `order` in sync with the layers and keeps it so. */
function transpose(state: Ordering): void {
  const { order, up, down } = state;
  let improved = true;
  let guard = 0;
  while (improved && guard < 4) {
    improved = false;
    guard += 1;
    for (const lay of state.layers) {
      for (let i = 0; i < lay.length - 1; i += 1) {
        const a = lay[i];
        const b = lay[i + 1];
        const before = pairCrossings(up, a, b, order) + pairCrossings(down, a, b, order);
        const after = pairCrossings(up, b, a, order) + pairCrossings(down, b, a, order);
        if (after < before) {
          lay[i] = b;
          lay[i + 1] = a;
          order[a] = i + 1;
          order[b] = i;
          improved = true;
        }
      }
    }
  }
}
/** Crossings between the edges of two neighbours of a layer toward one adjacent
 *  layer, `first` being placed before `second`: one crossing per pair of ends
 *  placed in the opposite order. */
function pairCrossings(adj: Adjacency, first: number, second: number, order: Int32Array): number {
  let count = 0;
  for (let f = adj.start[first]; f < adj.start[first + 1]; f += 1) {
    const place = order[adj.list[f]];
    for (let s = adj.start[second]; s < adj.start[second + 1]; s += 1) {
      if (place > order[adj.list[s]]) count += 1;
    }
  }
  return count;
}
//=============================================================================
function totalCrossings(state: Ordering): number {
  let total = 0;
  for (let l = 1; l < state.layers.length; l += 1) total += crossingsBetween(state, l);
  return total;
}
/** Count edge crossings between layer `l` and the one before it, using the
 *  standard "sort lower endpoints by upper order, count inversions" formulation.
 *  Expects `order` in sync with the layers. */
function crossingsBetween(state: Ordering, l: number): number {
  const seq: number[] = [];
  for (const lower of state.layers[l]) {
    const ups = neighbourPlaces(state.up, lower, state.order).sort((a, b) => a - b);
    for (const u of ups) seq.push(u);
  }
  return countInversions(seq);
}
//=============================================================================
function countInversions(arr: number[]): number {
  if (arr.length < 2) return 0;
  const tmp = new Array(arr.length);
  const sort = (lo: number, hi: number): number => {
    if (hi - lo < 2) return 0;
    const mid = (lo + hi) >> 1;
    let count = sort(lo, mid) + sort(mid, hi);
    let i = lo;
    let j = mid;
    let k = lo;
    while (i < mid && j < hi) {
      if (arr[i] <= arr[j]) tmp[k++] = arr[i++];
      else {
        tmp[k++] = arr[j++];
        count += mid - i;
      }
    }
    while (i < mid) tmp[k++] = arr[i++];
    while (j < hi) tmp[k++] = arr[j++];
    for (let t = lo; t < hi; t += 1) arr[t] = tmp[t];
    return count;
  };
  return sort(0, arr.length);
}
//=============================================================================
function assignCoordinates(
  layers: number[][],
  vertices: Vertex[],
  opt: Required<LayoutOptions>
): void {
  const gap = opt.nodeGap;
  for (const lay of layers) {
    let y = 0;
    for (const vi of lay) {
      const v = vertices[vi];
      v.center = y + v.height / 2;
      y += v.height + gap;
    }
  }

  const priority = (vi: number): number => {
    const v = vertices[vi];
    if (v.dummy) return Number.MAX_SAFE_INTEGER; // straighten long edges first
    return v.up.length + v.down.length; // busier nodes settle before quiet ones
  };

  for (let pass = 0; pass < opt.coordPasses; pass += 1) {
    const downward = pass % 2 === 0;
    const range = downward
      ? [...Array(layers.length).keys()]
      : [...Array(layers.length).keys()].reverse();
    for (const l of range) {
      alignLayer(layers[l], vertices, downward, priority, gap);
    }
  }
}
/** Move each node of a layer toward the median of its reference-side neighbours,
 *  honouring node priority (dummies win) and the minimum vertical separation. */
function alignLayer(
  lay: number[],
  vertices: Vertex[],
  useUp: boolean,
  priority: (vi: number) => number,
  gap: number
): void {
  const n = lay.length;
  if (n === 0) return;
  const target = new Array(n).fill(NaN);
  for (let k = 0; k < n; k += 1) {
    const v = vertices[lay[k]];
    const neigh = useUp ? v.up : v.down;
    if (neigh.length) {
      const centres = neigh.map((ni) => vertices[ni].center).sort((a, b) => a - b);
      target[k] = median(centres);
    }
  }
  const minSep = new Array(n).fill(0);
  for (let k = 1; k < n; k += 1) {
    minSep[k] = vertices[lay[k - 1]].height / 2 + vertices[lay[k]].height / 2 + gap;
  }
  const prio = lay.map((vi) => priority(vi));
  const orderByPrio = [...Array(n).keys()].sort((a, b) => prio[b] - prio[a] || a - b);

  const center = lay.map((vi) => vertices[vi].center);
  for (const k of orderByPrio) {
    if (Number.isNaN(target[k])) continue;
    if (target[k] > center[k]) {
      // Move down; blocked by the first equal-or-higher-priority node below.
      let need = 0;
      let cap = Infinity;
      for (let j = k + 1; j < n; j += 1) {
        need += minSep[j];
        if (prio[j] >= prio[k]) {
          cap = center[j] - need;
          break;
        }
      }
      const nc = Math.min(target[k], cap);
      if (nc > center[k]) {
        center[k] = nc;
        for (let j = k + 1; j < n; j += 1) {
          const minC = center[j - 1] + minSep[j];
          if (center[j] < minC) center[j] = minC;
          else break;
        }
      }
    } else if (target[k] < center[k]) {
      let need = 0;
      let cap = -Infinity;
      for (let j = k - 1; j >= 0; j -= 1) {
        need += minSep[j + 1];
        if (prio[j] >= prio[k]) {
          cap = center[j] + need;
          break;
        }
      }
      const nc = Math.max(target[k], cap);
      if (nc < center[k]) {
        center[k] = nc;
        for (let j = k - 1; j >= 0; j -= 1) {
          const maxC = center[j + 1] - minSep[j + 1];
          if (center[j] > maxC) center[j] = maxC;
          else break;
        }
      }
    }
  }
  for (let k = 0; k < n; k += 1) vertices[lay[k]].center = center[k];
}
//=============================================================================
function median(sorted: number[]): number {
  const m = Math.floor(sorted.length / 2);
  return sorted.length % 2 === 1 ? sorted[m] : (sorted[m - 1] + sorted[m]) / 2;
}
//=============================================================================
function layoutSingletonGrid(
  singletons: LayoutNode[],
  opt: Required<LayoutOptions>,
  startY: number,
  positions: LayoutPositions
): void {
  const sorted = singletons.slice().sort((a, b) => (a.id < b.id ? -1 : a.id > b.id ? 1 : 0));
  const cols = Math.max(1, Math.ceil(Math.sqrt(sorted.length)));
  const cellW = Math.max(...sorted.map((s) => s.width)) + opt.layerGap;
  let col = 0;
  let rowHeight = 0;
  let y = startY;
  for (const s of sorted) {
    const x = opt.marginX + col * cellW;
    positions.set(s.id, { x, y });
    rowHeight = Math.max(rowHeight, s.height);
    col += 1;
    if (col >= cols) {
      col = 0;
      y += rowHeight + opt.nodeGap;
      rowHeight = 0;
    }
  }
}
//=============================================================================
function finalizeToGrid(
  positions: LayoutPositions,
  opt: Required<LayoutOptions>,
  heights: Map<string, number>
): void {
  let minX = Infinity;
  let minY = Infinity;
  for (const p of positions.values()) {
    minX = Math.min(minX, p.x);
    minY = Math.min(minY, p.y);
  }
  const g = opt.gridSize;
  for (const [id, p] of positions) {
    const h = heights.get(id) || 0;
    const x = Math.round((p.x - minX + opt.marginX) / g) * g;
    // Snap the vertical CENTRE to the grid, not the top edge: a block of odd height
    // snapped by its top would put its centred port half a cell off the grid, and a wire
    // between two such blocks would show a small jog.
    const centreY = p.y - minY + opt.marginY + h / 2;
    const y = Math.round(centreY / g) * g - h / 2;
    positions.set(id, { x, y });
  }
}
//=============================================================================
