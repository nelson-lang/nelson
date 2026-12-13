//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { describe, it, expect } from 'vitest';
import { computeAutoLayout } from './auto-layout.js';
import type { LayoutNode, LayoutEdge, LayoutPositions } from './auto-layout.js';
//=============================================================================
function node(id: string, width = 80, height = 60): LayoutNode {
  return { id, width, height };
}
//=============================================================================
function centreX(pos: { x: number; y: number }, n: LayoutNode) {
  return pos.x + n.width / 2;
}
//=============================================================================
function centreY(pos: { x: number; y: number }, n: LayoutNode) {
  return pos.y + n.height / 2;
}
//=============================================================================
describe('computeAutoLayout', () => {
  it('lays a simple chain left-to-right in strictly increasing columns', () => {
    const nodes = [node('a'), node('b'), node('c')];
    const edges: LayoutEdge[] = [
      { from: 'a', to: 'b' },
      { from: 'b', to: 'c' },
    ];
    const pos = computeAutoLayout(nodes, edges);
    expect(pos.get('a')!.x).toBeLessThan(pos.get('b')!.x);
    expect(pos.get('b')!.x).toBeLessThan(pos.get('c')!.x);
  });

  it('keeps a straight chain vertically aligned (edges are straight)', () => {
    const nodes = [node('a'), node('b'), node('c')];
    const edges: LayoutEdge[] = [
      { from: 'a', to: 'b' },
      { from: 'b', to: 'c' },
    ];
    const pos = computeAutoLayout(nodes, edges);
    const cy = (id: string) => centreY(pos.get(id)!, node(id));
    expect(cy('a')).toBeCloseTo(cy('b'), 5);
    expect(cy('b')).toBeCloseTo(cy('c'), 5);
  });

  it('places a fan-out source left of all its targets', () => {
    const nodes = [node('src'), node('t1'), node('t2'), node('t3')];
    const edges: LayoutEdge[] = [
      { from: 'src', to: 't1' },
      { from: 'src', to: 't2' },
      { from: 'src', to: 't3' },
    ];
    const pos = computeAutoLayout(nodes, edges);
    for (const t of ['t1', 't2', 't3']) {
      expect(pos.get('src')!.x).toBeLessThan(pos.get(t)!.x);
    }
    expect(pos.get('t1')!.x).toBe(pos.get('t2')!.x);
    expect(pos.get('t2')!.x).toBe(pos.get('t3')!.x);
    const ys = ['t1', 't2', 't3'].map((t) => pos.get(t)!.y);
    expect(new Set(ys).size).toBe(3);
  });

  it('handles a feedback loop, reversing the true feedback edge', () => {
    // Classic control loop with a reference source:
    //   ref -> sum -> ctrl -> plant -> (feedback) sum, plant -> scope.
    // The step/reference is the only in-degree-0 node, so the loop must be
    // broken at plant -> sum and the forward chain stays left-to-right.
    const nodes = [node('ref'), node('sum'), node('ctrl'), node('plant'), node('scope')];
    const edges: LayoutEdge[] = [
      { from: 'ref', to: 'sum' },
      { from: 'sum', to: 'ctrl' },
      { from: 'ctrl', to: 'plant' },
      { from: 'plant', to: 'sum' }, // feedback (back edge)
      { from: 'plant', to: 'scope' },
    ];
    const pos = computeAutoLayout(nodes, edges);
    expect(pos.size).toBe(5);
    expect(pos.get('ref')!.x).toBeLessThan(pos.get('sum')!.x);
    expect(pos.get('sum')!.x).toBeLessThan(pos.get('ctrl')!.x);
    expect(pos.get('ctrl')!.x).toBeLessThan(pos.get('plant')!.x);
  });

  it('never overlaps two blocks in the same column', () => {
    const nodes = Array.from({ length: 6 }, (_, i) => node(`t${i}`));
    const edges: LayoutEdge[] = nodes.map((n) => ({ from: 'src', to: n.id }));
    nodes.unshift(node('src'));
    const pos = computeAutoLayout(nodes, edges);
    const byCol = new Map<number, Array<{ id: string; y0: number; y1: number }>>();
    for (const n of nodes) {
      const p = pos.get(n.id)!;
      const list = byCol.get(p.x) || [];
      list.push({ id: n.id, y0: p.y, y1: p.y + n.height });
      byCol.set(p.x, list);
    }
    for (const list of byCol.values()) {
      list.sort((a, b) => a.y0 - b.y0);
      for (let i = 1; i < list.length; i += 1) {
        expect(list[i].y0).toBeGreaterThanOrEqual(list[i - 1].y1);
      }
    }
  });

  it('packs isolated blocks into a grid rather than a single tall column', () => {
    const nodes = Array.from({ length: 9 }, (_, i) => node(`iso${i}`));
    const pos = computeAutoLayout(nodes, []);
    const xs = new Set([...pos.values()].map((p) => p.x));
    const ys = new Set([...pos.values()].map((p) => p.y));
    // A 3x3 grid: several distinct columns and rows, not one column.
    expect(xs.size).toBeGreaterThan(1);
    expect(ys.size).toBeGreaterThan(1);
  });

  it('is deterministic (same input yields identical output)', () => {
    const nodes = [node('a'), node('b'), node('c'), node('d')];
    const edges: LayoutEdge[] = [
      { from: 'a', to: 'b' },
      { from: 'a', to: 'c' },
      { from: 'b', to: 'd' },
      { from: 'c', to: 'd' },
    ];
    const p1 = computeAutoLayout(nodes, edges);
    const p2 = computeAutoLayout(nodes, edges);
    for (const [id, p] of p1) {
      expect(p2.get(id)).toEqual(p);
    }
  });

  it('snaps the left edge and the vertical centre to the grid', () => {
    const nodes = [node('a', 80, 60), node('b', 100, 70)];
    const edges: LayoutEdge[] = [{ from: 'a', to: 'b' }];
    const pos = computeAutoLayout(nodes, edges, { gridSize: 10 });
    for (const n of nodes) {
      const p = pos.get(n.id)!;
      expect(p.x % 10).toBe(0); // left edge on the grid (columns)
      expect((p.y + n.height / 2) % 10).toBe(0); // vertical centre on the grid
    }
  });

  it('aligns the ports of a straight single-port chain even with odd heights', () => {
    // Two centred-port blocks of different height: their centres (hence their
    // centred ports) must land on the same grid line so the wire is straight.
    const nodes = [node('a', 80, 60), node('b', 80, 70)];
    const edges: LayoutEdge[] = [{ from: 'a', to: 'b' }];
    const pos = computeAutoLayout(nodes, edges);
    const ca = pos.get('a')!.y + 60 / 2;
    const cb = pos.get('b')!.y + 70 / 2;
    expect(ca).toBeCloseTo(cb, 5);
  });

  it('reduces crossings on a two-layer bipartite tangle', () => {
    // Edges deliberately cross if the natural order is kept: a->y, b->x.
    const nodes = [node('a'), node('b'), node('x'), node('y')];
    const edges: LayoutEdge[] = [
      { from: 'a', to: 'y' },
      { from: 'b', to: 'x' },
    ];
    const pos = computeAutoLayout(nodes, edges);
    // After ordering, a should be on the same side as y and b as x, so the
    // vertical order of {a,b} matches {y,x}: crossing removed.
    const aAboveB = pos.get('a')!.y < pos.get('b')!.y;
    const yAboveX = pos.get('y')!.y < pos.get('x')!.y;
    expect(aAboveB).toBe(yAboveX);
  });
});
//=============================================================================
type Graph = { nodes: LayoutNode[]; edges: LayoutEdge[] };
//=============================================================================
// Repeatable numbers in [0, 1), so that the generated graphs never change.
function sequence(seed: number): () => number {
  let s = seed;
  return () => (s = (s * 1664525 + 1013904223) % 4294967296) / 4294967296;
}
//=============================================================================
/** A long flow: each block is fed by one of the few blocks before it, and some
 *  feedback edges close loops. */
function flowGraph(count: number, seed: number, feedbacks: number, prefix = 'm'): Graph {
  const next = sequence(seed);
  const nodes: LayoutNode[] = [];
  const edges: LayoutEdge[] = [];
  for (let i = 0; i < count; i += 1) nodes.push(node(`${prefix}${i}`, 80, 40));
  for (let i = 1; i < count; i += 1) {
    const from = Math.max(0, i - 1 - Math.floor(next() * 4));
    edges.push({ from: `${prefix}${from}`, to: `${prefix}${i}` });
  }
  for (let i = 0; i < feedbacks; i += 1) {
    const to = 10 + Math.floor(next() * (count - 20));
    edges.push({ from: `${prefix}${to + 5}`, to: `${prefix}${to}` });
  }
  return { nodes, edges };
}
//=============================================================================
/** A spanning tree plus `extra` edges between random blocks: cycles, long edges,
 *  repeated edges and self-loops, with varied block sizes. */
function randomGraph(count: number, extra: number, seed: number, prefix = 'n'): Graph {
  const next = sequence(seed);
  const nodes: LayoutNode[] = [];
  const edges: LayoutEdge[] = [];
  for (let i = 0; i < count; i += 1) {
    const width = 60 + Math.floor(next() * 60);
    nodes.push(node(`${prefix}${i}`, width, 30 + Math.floor(next() * 40)));
  }
  for (let i = 1; i < count; i += 1) {
    edges.push({ from: `${prefix}${Math.floor(next() * i)}`, to: `${prefix}${i}` });
  }
  for (let i = 0; i < extra; i += 1) {
    const from = Math.floor(next() * count);
    edges.push({ from: `${prefix}${from}`, to: `${prefix}${Math.floor(next() * count)}` });
  }
  return { nodes, edges };
}
//=============================================================================
/** Blocks in columns, each fed by one or two blocks of the column before, so
 *  that every edge joins two neighbouring columns. */
function ladderGraph(columns: number, rows: number, seed: number): Graph {
  const next = sequence(seed);
  const nodes: LayoutNode[] = [];
  const edges: LayoutEdge[] = [];
  for (let c = 0; c < columns; c += 1) {
    for (let r = 0; r < rows; r += 1) {
      nodes.push(node(`c${c}r${r}`));
      if (c === 0) continue;
      const feeds = 1 + Math.floor(next() * 2);
      for (let k = 0; k < feeds; k += 1) {
        edges.push({ from: `c${c - 1}r${Math.floor(next() * rows)}`, to: `c${c}r${r}` });
      }
    }
  }
  return { nodes, edges };
}
//=============================================================================
/** A 13-block regulation loop: PI controller, saturation, disturbance, plant,
 *  sensor feedback and two instruments. */
function regulationLoop(): Graph {
  const nodes = [
    node('Step', 30, 30),
    node('Err', 30, 30),
    node('Kp', 40, 30),
    node('Int', 30, 30),
    node('Ki', 40, 30),
    node('PI', 30, 30),
    node('Sat', 30, 30),
    node('Dist', 30, 30),
    node('Add', 30, 30),
    node('Plant', 60, 40),
    node('Scope', 30, 40),
    node('Sensor', 40, 30),
    node('Log', 60, 30),
  ];
  const pairs = [
    ['Step', 'Err'],
    ['Err', 'Kp'],
    ['Err', 'Int'],
    ['Int', 'Ki'],
    ['Kp', 'PI'],
    ['Ki', 'PI'],
    ['PI', 'Sat'],
    ['Sat', 'Add'],
    ['Dist', 'Add'],
    ['Add', 'Plant'],
    ['Plant', 'Scope'],
    ['Plant', 'Sensor'],
    ['Sensor', 'Err'],
    ['Plant', 'Log'],
    ['Step', 'Scope'],
  ];
  return { nodes, edges: pairs.map(([from, to]) => ({ from, to })) };
}
//=============================================================================
/** Nested and two-block cycles, where every block of the loops has an input. */
function cyclesGraph(): Graph {
  const ids = ['a', 'b', 'c', 'd', 'e', 'f', 'g', 'h'];
  const pairs = [
    ['a', 'b'],
    ['b', 'a'],
    ['b', 'c'],
    ['c', 'd'],
    ['d', 'b'],
    ['d', 'e'],
    ['e', 'f'],
    ['f', 'c'],
    ['f', 'g'],
    ['g', 'h'],
    ['h', 'g'],
    ['h', 'a'],
  ];
  return { nodes: ids.map((id) => node(id)), edges: pairs.map(([from, to]) => ({ from, to })) };
}
//=============================================================================
/** A small acyclic graph in one part. Every link goes from a lower block number to
 *  a higher one; the blocks join in a random order, so sources sit anywhere. */
function smallAcyclic(
  count: number,
  seed: number,
  extra: number
): { graph: Graph; links: Array<[number, number]> } {
  const next = sequence(seed);
  const links: Array<[number, number]> = [];
  const add = (a: number, b: number) => {
    const link: [number, number] = [Math.min(a, b), Math.max(a, b)];
    if (a !== b && !links.some(([p, q]) => p === link[0] && q === link[1])) links.push(link);
  };
  const order = Array.from({ length: count }, (_, i) => i);
  for (let i = count - 1; i > 0; i -= 1) {
    const j = Math.floor(next() * (i + 1));
    [order[i], order[j]] = [order[j], order[i]];
  }
  for (let k = 1; k < count; k += 1) add(order[k], order[Math.floor(next() * k)]);
  for (let k = 0; k < extra; k += 1) add(Math.floor(next() * count), Math.floor(next() * count));
  const nodes = order.map((_, i) => node(`d${i}`));
  return {
    graph: { nodes, edges: links.map(([a, b]) => ({ from: `d${a}`, to: `d${b}` })) },
    links,
  };
}
//=============================================================================
/** Smallest total span over every way of putting the blocks in columns, each link
 *  going at least one column right. Links go from a lower block number to a higher one. */
function smallestSpan(count: number, links: Array<[number, number]>): number {
  const column = new Array<number>(count).fill(0);
  let best = Infinity;
  const place = (i: number) => {
    if (i === count) {
      best = Math.min(
        best,
        links.reduce((sum, [a, b]) => sum + column[b] - column[a], 0)
      );
      return;
    }
    let lowest = 0;
    for (const [a, b] of links) if (b === i) lowest = Math.max(lowest, column[a] + 1);
    for (let c = lowest; c < count; c += 1) {
      column[i] = c;
      place(i + 1);
    }
  };
  place(0);
  return best;
}
//=============================================================================
function merge(...graphs: Graph[]): Graph {
  return { nodes: graphs.flatMap((g) => g.nodes), edges: graphs.flatMap((g) => g.edges) };
}
//=============================================================================
/** Three independent diagrams and five unconnected blocks, as one model. */
function separateParts(): { whole: Graph; parts: Graph[] } {
  const lone: Graph = { nodes: [0, 1, 2, 3, 4].map((i) => node(`alone${i}`)), edges: [] };
  const parts = [flowGraph(40, 5, 3, 'p'), randomGraph(25, 12, 9, 'q'), regulationLoop(), lone];
  return { whole: merge(...parts), parts };
}
//=============================================================================
/** Short signature of a layout: it changes as soon as one block moves. */
function signature(graph: Graph, pos: LayoutPositions): string {
  let hash = 2166136261;
  let total = 0;
  for (const n of graph.nodes) {
    const p = pos.get(n.id)!;
    total += p.x + p.y;
    const text = `${n.id}:${p.x}:${p.y};`;
    for (let i = 0; i < text.length; i += 1) {
      hash = Math.imul(hash ^ text.charCodeAt(i), 16777619);
    }
  }
  return `${pos.size}/${(hash >>> 0).toString(16)}/${total}`;
}
//=============================================================================
/** True when two blocks of the drawing share some area. */
function hasOverlap(graph: Graph, pos: LayoutPositions): boolean {
  const boxes = graph.nodes.map((n) => ({ ...pos.get(n.id)!, w: n.width, h: n.height }));
  for (let i = 0; i < boxes.length; i += 1) {
    for (let j = i + 1; j < boxes.length; j += 1) {
      const a = boxes[i];
      const b = boxes[j];
      if (a.x < b.x + b.w && b.x < a.x + a.w && a.y < b.y + b.h && b.y < a.y + a.h) return true;
    }
  }
  return false;
}
//=============================================================================
type Point = { x: number; y: number };
/** Crossings between the straight lines that join the centres of connected blocks. */
function centreLineCrossings(graph: Graph, pos: LayoutPositions): number {
  const sizes = new Map(graph.nodes.map((n) => [n.id, n]));
  const centre = (id: string): Point => {
    const n = sizes.get(id)!;
    return { x: centreX(pos.get(id)!, n), y: centreY(pos.get(id)!, n) };
  };
  const side = (p: Point, q: Point, r: Point) =>
    (q.x - p.x) * (r.y - p.y) - (q.y - p.y) * (r.x - p.x);
  const seen = new Set<string>();
  const lines = graph.edges.filter((e) => {
    const key = `${e.from}>${e.to}`;
    if (e.from === e.to || seen.has(key)) return false;
    seen.add(key);
    return true;
  });
  let count = 0;
  for (let i = 0; i < lines.length; i += 1) {
    const a = centre(lines[i].from);
    const b = centre(lines[i].to);
    for (let j = i + 1; j < lines.length; j += 1) {
      const ends = [lines[j].from, lines[j].to];
      if (ends.includes(lines[i].from) || ends.includes(lines[i].to)) continue;
      const c = centre(ends[0]);
      const d = centre(ends[1]);
      if (side(c, d, a) * side(c, d, b) < 0 && side(a, b, c) * side(a, b, d) < 0) count += 1;
    }
  }
  return count;
}
//=============================================================================
// Signatures of the drawings with the input starting order alone, as [sinks in the
// last column, sinks left in place]: one changes as soon as a block moves.
const RECORDED: Array<[string, Graph, string, string]> = [
  ['regulation loop', regulationLoop(), '13/34fa0580/8505', '13/34fa0580/8505'],
  ['cycles', cyclesGraph(), '8/b10b15c/3770', '8/b10b15c/3770'],
  ['flow of 60', flowGraph(60, 11, 4), '60/9998098a/174590', '60/ba51b711/151760'],
  ['flow of 150', flowGraph(150, 11, 10), '150/be429607/977210', '150/88f87d19/762640'],
  ['flow of 300', flowGraph(300, 11, 20), '300/82f49390/3975360', '300/e51b2301/2875470'],
  ['random 40', randomGraph(40, 30, 3), '40/82312049/75772', '40/2593876d/64432'],
  ['random 300', randomGraph(300, 150, 7), '300/d00911f/2392239', '300/4c401059/1697449'],
  ['separate parts', separateParts().whole, '83/7215b56b/179625', '83/88e6d00/137545'],
];
//=============================================================================
// Loops that differ only by their block names or creation order, with the
// expected columns from left to right.
const NAMED_LOOPS: Array<[string, string[], string[], string]> = [
  [
    'names in loop order',
    ['S0', 'A', 'B', 'C', 'D', 'K0'],
    ['S0>A', 'A>B', 'B>C', 'C>D', 'D>A', 'C>K0'],
    'D,S0 | A | B | C | K0',
  ],
  [
    'created backwards',
    ['K0', 'D', 'C', 'B', 'A', 'S0'],
    ['S0>A', 'A>B', 'B>C', 'C>D', 'D>A', 'C>K0'],
    'D,S0 | A | B | C | K0',
  ],
  [
    'names against loop',
    ['S0', 'D', 'C', 'B', 'A', 'K0'],
    ['S0>D', 'D>C', 'C>B', 'B>A', 'A>D', 'B>K0'],
    'S0 | D | C | B | A,K0',
  ],
  [
    'letter case',
    ['S0', 'a', 'B', 'c', 'D', 'K0'],
    ['S0>a', 'a>B', 'B>c', 'c>D', 'D>a', 'c>K0'],
    'c | D,K0,S0 | a | B',
  ],
  [
    'numbers',
    ['S0', 'm9', 'm10', 'm11', 'm12', 'K0'],
    ['S0>m9', 'm9>m10', 'm10>m11', 'm11>m12', 'm12>m9', 'm11>K0'],
    'S0 | m9 | m10 | m11 | K0,m12',
  ],
  [
    'entry in the middle',
    ['S0', 'A', 'B', 'C', 'D', 'K0'],
    ['S0>C', 'A>B', 'B>C', 'C>D', 'D>A', 'A>K0'],
    'D | A | B,K0,S0 | C',
  ],
  [
    'late named ends',
    ['Z', 'A', 'B', 'C', 'D', 'Y'],
    ['Z>A', 'A>B', 'B>C', 'C>D', 'D>A', 'C>Y'],
    'D,Z | A | B | C | Y',
  ],
  [
    'plain control loop',
    ['Step', 'Add', 'Ctrl', 'Plant', 'Scope'],
    ['Step>Add', 'Add>Ctrl', 'Ctrl>Plant', 'Plant>Scope', 'Plant>Add'],
    'Plant,Step | Add,Scope | Ctrl',
  ],
  [
    'control loop other names',
    ['Step', 'Sum', 'Gain', 'Motor', 'Scope'],
    ['Step>Sum', 'Sum>Gain', 'Gain>Motor', 'Motor>Scope', 'Motor>Sum'],
    'Step | Sum | Gain | Motor | Scope',
  ],
  [
    'two loops sharing a block',
    ['S0', 'A', 'B', 'C', 'D', 'E', 'K0'],
    ['S0>A', 'A>B', 'B>C', 'C>A', 'C>D', 'D>E', 'E>C', 'E>K0'],
    'E | C,K0,S0 | A,D | B',
  ],
  ['no ends', ['A', 'B', 'C', 'D'], ['A>B', 'B>C', 'C>D', 'D>A'], 'D | A | B | C'],
  [
    'spaces and digits',
    ['S0', 'Gain 2', 'Gain1', 'gain3', 'Gain_4', 'K0'],
    ['S0>Gain 2', 'Gain 2>Gain1', 'Gain1>gain3', 'gain3>Gain_4', 'Gain_4>Gain 2', 'gain3>K0'],
    'gain3 | Gain_4,K0,S0 | Gain 2 | Gain1',
  ],
];
//=============================================================================
describe('computeAutoLayout on generated graphs', () => {
  it.each(RECORDED)('keeps the recorded drawing of the %s', (_name, graph, sinksRight, inPlace) => {
    const options = { depthFirstStart: false };
    const right = computeAutoLayout(graph.nodes, graph.edges, {
      ...options,
      alignSinksRight: true,
    });
    expect(signature(graph, right)).toBe(sinksRight);
    const left = computeAutoLayout(graph.nodes, graph.edges, {
      ...options,
      alignSinksRight: false,
    });
    expect(signature(graph, left)).toBe(inPlace);
  });

  it.each(NAMED_LOOPS)('opens each loop at its last block id: %s', (_name, ids, links, columns) => {
    const edges = links.map((link) => {
      const [from, to] = link.split('>');
      return { from, to };
    });
    const pos = computeAutoLayout(
      ids.map((id) => node(id)),
      edges
    );
    const xs = [...new Set(ids.map((id) => pos.get(id)!.x))].sort((a, b) => a - b);
    const drawn = xs.map((x) =>
      ids
        .filter((id) => pos.get(id)!.x === x)
        .sort()
        .join(',')
    );
    expect(drawn.join(' | ')).toBe(columns);
  });

  it('leaves a sink next to its producer unless asked to align it', () => {
    const nodes = ['a', 'b', 'c', 'd', 'tap'].map((id) => node(id));
    const edges: LayoutEdge[] = [
      { from: 'a', to: 'b' },
      { from: 'b', to: 'c' },
      { from: 'c', to: 'd' },
      { from: 'a', to: 'tap' },
    ];
    const inPlace = computeAutoLayout(nodes, edges);
    expect(inPlace.get('tap')!.x).toBe(inPlace.get('b')!.x);
    expect(inPlace.get('tap')!.x).toBeLessThan(inPlace.get('c')!.x);
    const aligned = computeAutoLayout(nodes, edges, { alignSinksRight: true });
    expect(aligned.get('tap')!.x).toBe(aligned.get('d')!.x);
  });

  it('is deterministic on large graphs with cycles', () => {
    for (const graph of [flowGraph(300, 11, 20), randomGraph(300, 150, 7)]) {
      const first = computeAutoLayout(graph.nodes, graph.edges);
      const copy: Graph = {
        nodes: graph.nodes.map((n) => ({ ...n })),
        edges: graph.edges.map((e) => ({ ...e })),
      };
      const second = computeAutoLayout(copy.nodes, copy.edges);
      expect(second.size).toBe(graph.nodes.length);
      expect(signature(copy, second)).toBe(signature(graph, first));
    }
  });

  it('places every block of a graph with cycles, without overlap', () => {
    for (const graph of [cyclesGraph(), randomGraph(40, 30, 3), randomGraph(300, 150, 7)]) {
      for (const alignSinksRight of [true, false]) {
        const pos = computeAutoLayout(graph.nodes, graph.edges, { alignSinksRight });
        expect(pos.size).toBe(graph.nodes.length);
        for (const p of pos.values()) {
          expect(Number.isFinite(p.x) && Number.isFinite(p.y)).toBe(true);
        }
        expect(hasOverlap(graph, pos)).toBe(false);
      }
    }
  });

  it('puts the two blocks of a two-block cycle in different columns', () => {
    const nodes = [node('a'), node('b')];
    const pos = computeAutoLayout(nodes, [
      { from: 'a', to: 'b' },
      { from: 'b', to: 'a' },
    ]);
    expect(pos.get('a')!.x).not.toBe(pos.get('b')!.x);
  });

  it('stacks separate parts from the largest to the unconnected blocks', () => {
    const { whole, parts } = separateParts();
    const pos = computeAutoLayout(whole.nodes, whole.edges);
    expect(pos.size).toBe(whole.nodes.length);
    expect(hasOverlap(whole, pos)).toBe(false);
    const bands = parts.map((part) => ({
      top: Math.min(...part.nodes.map((n) => pos.get(n.id)!.y)),
      bottom: Math.max(...part.nodes.map((n) => pos.get(n.id)!.y + n.height)),
    }));
    for (let k = 1; k < bands.length; k += 1) {
      expect(bands[k].top).toBeGreaterThan(bands[k - 1].bottom);
    }
  });

  it('redraws from the second starting order only to halve the crossings', () => {
    // Every edge joins two neighbouring columns of same-width blocks, so the
    // centre lines cross exactly as the layout counts it.
    let redrawn = 0;
    for (let seed = 1; seed <= 60; seed += 1) {
      const graph = ladderGraph(3 + (seed % 7), 2 + (seed % 6), seed);
      const options = { alignSinksRight: false };
      const one = computeAutoLayout(graph.nodes, graph.edges, {
        ...options,
        depthFirstStart: false,
      });
      const two = computeAutoLayout(graph.nodes, graph.edges, options);
      const before = centreLineCrossings(graph, one);
      const after = centreLineCrossings(graph, two);
      if (signature(graph, one) === signature(graph, two)) {
        expect(after).toBe(before);
      } else {
        expect(2 * after).toBeLessThanOrEqual(before);
        redrawn += 1;
      }
    }
    expect(redrawn).toBeGreaterThan(0);
  });

  it('untangles long flows with the second starting order, never making one worse', () => {
    let gained = 0;
    for (const graph of [flowGraph(60, 11, 4), flowGraph(150, 11, 10), flowGraph(300, 11, 20)]) {
      const options = { alignSinksRight: false };
      const one = computeAutoLayout(graph.nodes, graph.edges, {
        ...options,
        depthFirstStart: false,
      });
      const two = computeAutoLayout(graph.nodes, graph.edges, options);
      const before = centreLineCrossings(graph, one);
      const after = centreLineCrossings(graph, two);
      expect(after).toBeLessThanOrEqual(before);
      gained += before - after;
      expect(hasOverlap(graph, two)).toBe(false);
    }
    expect(gained).toBeGreaterThan(0);
  });

  it('puts a source, or a chain of sources, next to its consumer', () => {
    const nodes = ['a', 'b', 'c', 'd', 'e', 'late', 's1', 's2'].map((id) => node(id));
    const pairs = [
      ['a', 'b'],
      ['b', 'c'],
      ['c', 'd'],
      ['d', 'e'],
      ['late', 'd'],
      ['s1', 's2'],
      ['s2', 'e'],
    ];
    const pos = computeAutoLayout(
      nodes,
      pairs.map(([from, to]) => ({ from, to }))
    );
    const x = (id: string) => pos.get(id)!.x;
    expect(x('late')).toBe(x('c'));
    expect(x('s2')).toBe(x('d'));
    expect(x('s1')).toBe(x('c'));
  });

  it('gives the links of an acyclic graph the smallest total span', () => {
    // Same-width blocks: one column every 160 with a gap of 80. Seeds 19, 25, 30, 61
    // and 104 need link swaps after the first tree; the others only the tree.
    const count = 7;
    for (let seed = 1; seed <= 110; seed += 1) {
      const { graph, links } = smallAcyclic(count, seed, seed % 7);
      const pos = computeAutoLayout(graph.nodes, graph.edges, { layerGap: 80 });
      const left = Math.min(...graph.nodes.map((n) => pos.get(n.id)!.x));
      const column = (i: number) => (pos.get(`d${i}`)!.x - left) / 160;
      let span = 0;
      for (const [a, b] of links) {
        expect(Number.isInteger(column(a)) && Number.isInteger(column(b))).toBe(true);
        expect(column(b)).toBeGreaterThan(column(a));
        span += column(b) - column(a);
      }
      expect(span).toBe(smallestSpan(count, links));
    }
  });

  it('draws every link of an acyclic flow left to right', () => {
    for (const graph of [flowGraph(150, 5, 0), flowGraph(300, 11, 0), ladderGraph(9, 6, 4)]) {
      const pos = computeAutoLayout(graph.nodes, graph.edges);
      for (const e of graph.edges) expect(pos.get(e.from)!.x).toBeLessThan(pos.get(e.to)!.x);
      expect(hasOverlap(graph, pos)).toBe(false);
    }
  });

  it('arranges 300 blocks in well under three seconds', () => {
    // aligned sinks add thousands of long-edge points: the costly case
    for (const alignSinksRight of [false, true]) {
      for (const graph of [flowGraph(300, 11, 20), randomGraph(300, 150, 7)]) {
        const start = performance.now();
        const pos = computeAutoLayout(graph.nodes, graph.edges, { alignSinksRight });
        const elapsed = performance.now() - start;
        expect(pos.size).toBe(300);
        expect(hasOverlap(graph, pos)).toBe(false);
        expect(elapsed).toBeLessThan(3000);
      }
    }
  });
});
//=============================================================================
