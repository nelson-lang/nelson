//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
/* eslint-disable @typescript-eslint/no-explicit-any */
import { GRID_SIZE } from '../utils/geometry.js';
import { FrontierHeap } from './frontier-heap.js';
import {
  buildBlockOccupancyMap,
  buildObstacleNearMap,
  buildWireNearMap,
  buildOccupancy,
  occupancyAddWire,
  pointKeyInt,
  buildObstacleOwners,
  wireNearMapMarkPoints,
  NEAR_1_OFFSETS,
  NEAR_2_OFFSETS,
} from './grid.js';
import type { Occupancy, OccupancyPointInfo } from './grid.js';
import {
  nearPortTurnPenalty,
  sharedJunctionPenalty,
  evaluatePathCost,
  portAccessBarred,
} from './cost.js';
import type { PortAccess } from './cost.js';
import {
  CELL_EDGE_H,
  CELL_EDGE_V,
  CELL_POINT,
  createSearchIndex,
  searchIndexAddWire,
  searchIndexCell,
  searchIndexSetOccupancy,
} from './search-index.js';
import type { SearchIndex } from './search-index.js';
import { RoutingConfig } from './types.js';
import type { RoutingSettings } from './types.js';
import {
  buildRouter2Input,
  applyRouter2Result,
  analyzeResultWireQuality,
  blockIdFromNodeId,
  densifyGridPath,
} from './post-process.js';
//=============================================================================
type Point = { x: number; y: number };
type RouterNode = { id: string | number; x: number; y: number; dir?: string | number };
type RouterConnection = {
  from: string | number;
  to: string | number;
  fromIndex?: number;
  toIndex?: number;
  key?: string;
  __ref?: any;
  points?: Point[];
};
//=============================================================================
type Obstacle = { x0: number; y0: number; x1: number; y1: number; owner?: string };
type PrevWiresMap = Map<string, Point[]> | Record<string, Point[]>;
type PrevSolution = { wires: PrevWiresMap } | null;
type Bounds = { minX: number; minY: number; maxX: number; maxY: number };
/** Returns { wires, cost, nearBreakdown, failures, settings, durationMs }. */
export function computeWireRoutes({
  nodes = [],
  connections = [],
  obstacles = [],
  prevSolution = null,
  settings = {},
}: {
  nodes?: RouterNode[];
  connections?: RouterConnection[];
  obstacles?: Obstacle[];
  prevSolution?: PrevSolution | null;
  settings?: RoutingSettings | Record<string, any>;
} = {}) {
  const startTime = Date.now();
  const opts = RoutingConfig(settings);

  const nodeMap = new Map<string | number, RouterNode>(
    nodes.map((node: RouterNode) => [node.id, node])
  );
  const connectionKeys = connections.map((conn: RouterConnection, idx: number) =>
    connectionKey(conn, idx)
  );
  const connectionMeta = new Map<
    string,
    { from?: any; to?: any; fromBlock?: string; toBlock?: string }
  >();
  connections.forEach((conn: RouterConnection, idx: number) => {
    const key = connectionKeys[idx];
    connectionMeta.set(key, {
      from: conn.from,
      to: conn.to,
      fromBlock: blockIdFromNodeId(conn.from),
      toBlock: blockIdFromNodeId(conn.to),
    });
  });

  const prevWires = new Map<string, any>();
  if (prevSolution && prevSolution.wires) {
    if (prevSolution.wires instanceof Map) {
      prevSolution.wires.forEach((wire: any, key: any) => prevWires.set(key, wire));
    } else {
      Object.entries(prevSolution.wires).forEach(([key, wire]) => prevWires.set(key, wire));
    }
  }

  // Previous-route points may arrive either as raw point arrays (from
  // buildRouter2Input) or as `{ points }` wire objects; normalize.
  const prevPointsOf = (key: string, minLen = 2): Point[] | null => {
    const wire = prevWires.get(key);
    if (!wire) return null;
    if (Array.isArray(wire)) return wire.length >= minLen ? (wire as Point[]) : null;
    if (Array.isArray(wire.points)) return wire.points.length >= minLen ? wire.points : null;
    return null;
  };

  const dirtyConnections = new Set();
  connections.forEach((conn: any, idx: number) => {
    const key = connectionKeys[idx];
    const dirty =
      !opts.incremental ||
      opts.fullOptimize ||
      opts.changedConnections.has(key) ||
      opts.changedNodes.has(conn.from) ||
      opts.changedNodes.has(conn.to) ||
      !prevWires.has(key);
    if (dirty) dirtyConnections.add(key);
  });

  const bounds = computeBounds(nodes, obstacles, opts.searchPadding ?? 20);
  const obstacleGrid = buildBlockOccupancyMap(obstacles);
  const obstacleNearMap = buildObstacleNearMap(obstacleGrid, bounds);
  const obstacleOwners = buildObstacleOwners(obstacles);
  const routedWires = new Map();

  const staticWires: { points: Point[]; meta: any }[] = [];
  connections.forEach((_: any, idx: number) => {
    const key = connectionKeys[idx];
    if (!dirtyConnections.has(key)) {
      const pts = prevPointsOf(key, 1);
      if (pts) {
        // Preserve the original wire object identity when it already has the
        // `{ points }` shape (raw arrays are wrapped for downstream use).
        const wire = prevWires.get(key);
        routedWires.set(key, Array.isArray(wire) ? { points: pts, key, cost: { total: 0 } } : wire);
        staticWires.push({ points: pts, meta: connectionMeta.get(key) });
      }
    }
  });

  let occupancy = buildOccupancy(staticWires);

  // Shared wire-near map, updated incrementally as wires land: rebuilding it per
  // connection cost O(diagram area) each time. Codes only strengthen on adds;
  // rip-up rebuilds.
  const mapWidth = bounds.maxX - bounds.minX + 1;
  const mapHeight = bounds.maxY - bounds.minY + 1;
  let sharedWireNearMap: Uint8Array =
    (buildWireNearMap(occupancy, bounds) as Uint8Array | null) ??
    new Uint8Array(mapWidth * mapHeight);

  // What every search of this pass shares (main loop, pinned legs, refine): the
  // cell index of obstacles and wires, and the A* scratch buffers.
  const index = createSearchIndex(bounds as Bounds, obstacles, occupancy);
  const portAccess = buildPortAccess(nodeMap, connections, index);
  const env: SearchEnv = {
    index,
    occupancy,
    obstacleNearMap,
    wireNearMap: sharedWireNearMap,
    bounds: bounds as Bounds,
    opts,
    scratch: makeSearchScratch(),
    portAccess: portAccess.owners,
    portAccessCells: portAccess.cells,
  };
  // A routed wire joins the occupancy, its cell index and the wire-near map.
  const landWire = (points: Point[], meta: any) => {
    occupancyAddWire(occupancy, points, meta);
    searchIndexAddWire(env.index, occupancy, points);
    wireNearMapMarkPoints(sharedWireNearMap, bounds, points);
  };
  // After a rip-up the occupancy is rebuilt, and its index and near map with it.
  const replaceOccupancy = (next: Occupancy) => {
    occupancy = next;
    sharedWireNearMap =
      (buildWireNearMap(occupancy, bounds) as Uint8Array | null) ??
      new Uint8Array(mapWidth * mapHeight);
    env.occupancy = occupancy;
    env.wireNearMap = sharedWireNearMap;
    searchIndexSetOccupancy(env.index, occupancy);
  };

  // Wall-clock budget. One search gets a few fair shares of the time left, so a
  // hard wire cannot starve the wires routed after it. Deterministic mode has no
  // clock: its searches are capped by maxExpansions.
  const deterministic = !!opts.deterministic;
  const passDeadline = startTime + (opts.maxTimeMs ?? 200);
  const searchDeadline = (wiresLeft: number): number => {
    if (deterministic) return Infinity;
    const now = Date.now();
    const left = passDeadline - now;
    if (left <= 0) return 0;
    const share = (left / Math.max(1, wiresLeft)) * SEARCH_FAIR_SHARES;
    return now + Math.min(left, Math.max(SEARCH_MIN_SLICE_MS, share));
  };

  // Bounded-region search: try the endpoints' window first (state buffers
  // scale with the window, not the diagram); widen when no path fits the window
  // (rare pathological detours). A port closed in by other wires has no path
  // anywhere and is not searched at all.
  const planWithBoundedSearch = (job: SearchJob): any => {
    if (portSealed(env, job)) return makeEmptyResult('no_path');
    const windowBounds = computeSearchBounds(job.from, job.to, bounds);
    const bounded: any = planSingleConnection(env, { ...job, searchBounds: windowBounds });
    if (bounded.points.length) return bounded;
    // Deterministic mode widens to the full bounds. The wall clock stops at a
    // larger window: a search of a whole large diagram cannot end in time.
    const wider = deterministic
      ? (bounds as Bounds)
      : computeSearchBounds(job.from, job.to, bounds, WIDE_SEARCH_WINDOW_MARGIN_CELLS);
    if (bounded.reason === 'timeout' && !deterministic) return bounded;
    if (sameBounds(wider, windowBounds)) return bounded;
    return planSingleConnection(env, { ...job, searchBounds: wider });
  };
  const costs: {
    total: number;
    length: number;
    turns: number;
    hops: number;
    near: number;
    failed: number;
  } = {
    total: 0,
    length: 0,
    turns: 0,
    hops: 0,
    near: 0,
    failed: 0,
  };
  const nearBreakdown: { wire1: number; wire2: number; obs1: number; obs2: number } = {
    wire1: 0,
    wire2: 0,
    obs1: 0,
    obs2: 0,
  };
  const failures: Array<{
    key: string;
    from?: any;
    to?: any;
    reason?: string;
    start?: Point & { dir?: any };
    end?: Point & { dir?: any };
  }> = [];

  // Sort connections: feedback wires (going backwards, from.x > to.x) first
  // since they need clean routing space; then by Manhattan distance (longest first).
  const routingOrder = connections.map((conn: RouterConnection, idx: number) => {
    const from = nodeMap.get(conn.from) as RouterNode | undefined;
    const to = nodeMap.get(conn.to) as RouterNode | undefined;
    const dist = from && to ? Math.abs(from.x - to.x) + Math.abs(from.y - to.y) : 0;
    const backward = from && to && from.x > to.x ? (from.x - to.x) * 2 : 0;
    return { idx, score: dist + backward };
  });
  // Deterministic order: score descending, then connection key ascending. The key
  // is content-based (not positional), so equal-score connections route in the
  // same order whatever the input array order.
  routingOrder.sort((a: any, b: any) => {
    if (a.score !== b.score) return b.score - a.score;
    const ka = connectionKeys[a.idx];
    const kb = connectionKeys[b.idx];
    return ka < kb ? -1 : ka > kb ? 1 : a.idx - b.idx;
  });

  // Searches stopped by their time slice wait for a second round, run with the
  // time the other wires left.
  const deferred: number[] = [];
  let wiresLeft = dirtyConnections.size;
  const routeConnection = (idx: number, lastRound: boolean) => {
    const conn = connections[idx] as RouterConnection;
    const key = connectionKeys[idx];
    const from = nodeMap.get(conn.from) as any;
    const to = nodeMap.get(conn.to) as any;
    const deadline = searchDeadline(wiresLeft);
    wiresLeft -= 1;
    if (!from || !to) {
      costs.failed += 1;
      return;
    }
    const failWith = (reason: string) => {
      costs.failed += 1;
      failures.push({
        key,
        from: from.id,
        to: to.id,
        reason,
        start: { x: from.x, y: from.y, dir: from.dir },
        end: { x: to.x, y: to.y, dir: to.dir },
      });
    };
    if (deadline === 0) {
      failWith('timeout');
      return;
    }
    const wireNearMap = sharedWireNearMap;
    const meta = {
      from: conn.from,
      to: conn.to,
      key,
      fromBlock: blockIdFromNodeId(conn.from),
      toBlock: blockIdFromNodeId(conn.to),
    };

    // Pinned wire: keep the user-anchored chain verbatim and route only the free
    // sub-paths port -> firstPin and lastPin -> port. Falls back to keeping the
    // whole previous shape when a free end cannot be routed.
    const pinnedRaw = prevPointsOf(key, 2);
    if (pinnedRaw && pinnedRaw.some((p: any) => (p as any).pin)) {
      const routeConstrainedPinned = (): any | null => {
        const pts = densifyGridPath(pinnedRaw) as any[];
        let firstPin = -1;
        let lastPin = -1;
        pts.forEach((p, i) => {
          if (p.pin) {
            if (firstPin < 0) firstPin = i;
            lastPin = i;
          }
        });
        // Pins at the very ends leave no free sub-path to route.
        if (firstPin <= 0 || lastPin >= pts.length - 1) return null;
        const dirName = (dx: number, dy: number) =>
          dx === 1 ? 'right' : dx === -1 ? 'left' : dy === 1 ? 'down' : 'up';
        const OPP: Record<string, string> = {
          right: 'left',
          left: 'right',
          down: 'up',
          up: 'down',
        };
        const inDx = Math.sign(pts[firstPin].x - pts[firstPin - 1].x);
        const inDy = Math.sign(pts[firstPin].y - pts[firstPin - 1].y);
        const outDx = Math.sign(pts[lastPin + 1].x - pts[lastPin].x);
        const outDy = Math.sign(pts[lastPin + 1].y - pts[lastPin].y);
        if ((inDx === 0 && inDy === 0) || (outDx === 0 && outDy === 0)) return null;

        const routeLeg = (legFrom: any, legTo: any) =>
          planWithBoundedSearch({
            from: legFrom,
            to: legTo,
            meta,
            prevPoints: null,
            searchBounds: null,
            deadline,
          }) as any;

        // Head enters the first anchor colinear with the original approach;
        // tail leaves the last anchor colinear with the original departure.
        const headTo = {
          id: `${key}:pinhead`,
          x: pts[firstPin].x,
          y: pts[firstPin].y,
          dir: OPP[dirName(inDx, inDy)],
        };
        const head = routeLeg(from, headTo);
        if (!head.points.length) return null;
        const tailFrom = {
          id: `${key}:pintail`,
          x: pts[lastPin].x,
          y: pts[lastPin].y,
          dir: dirName(outDx, outDy),
        };
        const tail = routeLeg(tailFrom, to);
        if (!tail.points.length) return null;

        const chain = pts.slice(firstPin, lastPin + 1);
        // Anchors keep their pin flags: the chain's copies win over the
        // unpinned leg endpoints.
        const stitched = [...head.points.slice(0, -1), ...chain, ...tail.points.slice(1)];
        const nb = (w: any) => w.cost.nearBreakdown || {};
        return {
          points: stitched,
          cost: {
            total: head.cost.total + tail.cost.total,
            length: head.cost.length + tail.cost.length,
            turns: head.cost.turns + tail.cost.turns,
            hops: head.cost.hops + tail.cost.hops,
            near: head.cost.near + tail.cost.near,
            nearBreakdown: {
              wire1: (nb(head).wire1 ?? 0) + (nb(tail).wire1 ?? 0),
              wire2: (nb(head).wire2 ?? 0) + (nb(tail).wire2 ?? 0),
              obs1: (nb(head).obs1 ?? 0) + (nb(tail).obs1 ?? 0),
              obs2: (nb(head).obs2 ?? 0) + (nb(tail).obs2 ?? 0),
            },
          },
        };
      };

      const constrained = routeConstrainedPinned();
      const finalWire: any = constrained ?? {
        points: densifyGridPath(pinnedRaw).slice(),
        cost: {
          total: 0,
          length: 0,
          turns: 0,
          hops: 0,
          near: 0,
          nearBreakdown: { wire1: 0, wire2: 0, obs1: 0, obs2: 0 },
        },
        keptPrev: true,
      };
      finalWire.key = key;
      routedWires.set(key, finalWire);
      landWire(finalWire.points, meta);
      costs.total += finalWire.cost.total;
      costs.length += finalWire.cost.length;
      costs.turns += finalWire.cost.turns;
      costs.hops += finalWire.cost.hops;
      costs.near += finalWire.cost.near;
      nearBreakdown.wire1 += finalWire.cost.nearBreakdown?.wire1 ?? 0;
      nearBreakdown.wire2 += finalWire.cost.nearBreakdown?.wire2 ?? 0;
      nearBreakdown.obs1 += finalWire.cost.nearBreakdown?.obs1 ?? 0;
      nearBreakdown.obs2 += finalWire.cost.nearBreakdown?.obs2 ?? 0;
      return;
    }

    // Route hysteresis: the connection's previous route (densified, endpoints
    // unchanged) biases the search toward its own shape and competes against
    // the fresh result below.
    let hysteresisPrev: Point[] | null = null;
    if ((opts.reuseBonus ?? 0) > 0 || (opts.acceptThreshold ?? 0) > 0) {
      const rawPrev = prevPointsOf(key);
      if (rawPrev) {
        const densified = densifyGridPath(rawPrev);
        const first = densified[0];
        const last = densified[densified.length - 1];
        if (
          first &&
          last &&
          first.x === from.x &&
          first.y === from.y &&
          last.x === to.x &&
          last.y === to.y
        ) {
          hysteresisPrev = densified;
        }
      }
    }

    let result = planWithBoundedSearch({
      from: from as RouterNode,
      to: to as RouterNode,
      meta,
      prevPoints: hysteresisPrev,
      searchBounds: null,
      deadline,
    }) as any;
    if (result.points.length === 0) {
      if (!lastRound && !deterministic && result.reason === 'timeout') deferred.push(idx);
      else failWith(result.reason || 'no_path');
      return;
    }

    // Accept-only-if-better: keep the previous shape unless the fresh route
    // improves its true cost by at least acceptThreshold (and the previous
    // route is still feasible under current occupancy/obstacles).
    if (hysteresisPrev && (opts.acceptThreshold ?? 0) > 0) {
      const prevEval = evaluatePathCost(hysteresisPrev, {
        obstacles,
        obstacleGrid,
        obstacleNearMap,
        obstacleOwners,
        wireNearMap,
        occupancy,
        bounds: bounds as any,
        opts: opts as any,
        meta,
        portAccess: env.portAccess,
      });
      if (
        prevEval.feasible &&
        result.cost.total > (1 - (opts.acceptThreshold as number)) * prevEval.cost.total
      ) {
        result = {
          points: hysteresisPrev.slice(),
          cost: prevEval.cost,
          keptPrev: true,
        };
      }
    }

    result.key = key;
    routedWires.set(key, result);
    landWire(result.points, meta);
    costs.total += result.cost.total;
    costs.length += result.cost.length;
    costs.turns += result.cost.turns;
    costs.hops += result.cost.hops;
    costs.near += result.cost.near;
    nearBreakdown.wire1 += result.cost.nearBreakdown?.wire1 ?? 0;
    nearBreakdown.wire2 += result.cost.nearBreakdown?.wire2 ?? 0;
    nearBreakdown.obs1 += result.cost.nearBreakdown?.obs1 ?? 0;
    nearBreakdown.obs2 += result.cost.nearBreakdown?.obs2 ?? 0;
  };

  routingOrder.forEach(({ idx }: { idx: number }) => {
    if (dirtyConnections.has(connectionKeys[idx])) routeConnection(idx, false);
  });
  wiresLeft = deferred.length;
  for (const idx of deferred.slice()) routeConnection(idx, true);

  // Rip-up-and-reroute refinement: the worst wires (hops / wire proximity) are
  // removed from occupancy and rerouted with full knowledge of everyone else; the
  // batch is rolled back unless it strictly improves the lexicographic aggregate
  // (hops, near, turns, length).
  const refineIterations = opts.refineIterations ?? (opts.fullOptimize ? 2 : 0);

  const metaFor = (key: string) => {
    const m = connectionMeta.get(key) || {};
    return { ...m, key };
  };

  const rebuildOccupancy = (excluded: Set<string> | null) => {
    const occ = buildOccupancy(staticWires);
    const keys = Array.from(routedWires.keys()).sort();
    for (const key of keys) {
      if (excluded && excluded.has(key)) continue;
      if (!dirtyConnections.has(key)) continue; // statics already included
      const wire = routedWires.get(key);
      if (wire && Array.isArray(wire.points) && wire.points.length) {
        occupancyAddWire(occ, wire.points, metaFor(key));
      }
    }
    return occ;
  };

  const aggregateOf = (keys: string[]) => {
    const agg = { hops: 0, near: 0, turns: 0, length: 0 };
    for (const key of keys) {
      const c = routedWires.get(key)?.cost;
      if (!c) continue;
      agg.hops += c.hops || 0;
      agg.near += c.near || 0;
      agg.turns += c.turns || 0;
      agg.length += c.length || 0;
    }
    return agg;
  };
  const lexBetter = (a: any, b: any) =>
    a.hops !== b.hops
      ? a.hops < b.hops
      : a.near !== b.near
        ? a.near < b.near
        : a.turns !== b.turns
          ? a.turns < b.turns
          : a.length < b.length;

  for (let iter = 0; iter < refineIterations; iter += 1) {
    if (!deterministic && Date.now() - startTime > 0.7 * (opts.maxTimeMs ?? 200)) break;

    // Score badness of routed dirty wires A POSTERIORI: re-cost each route under the
    // FINAL occupancy (evaluatePathCost ignores the wire's own cells), so early
    // wires that later wires crowded (invisible to their at-routing-time cost)
    // become candidates too.
    const refineNearMap = sharedWireNearMap;
    const candidates: Array<{ key: string; badness: number; evalCost: any }> = [];
    for (const key of routedWires.keys()) {
      if (!dirtyConnections.has(key)) continue;
      const wire = routedWires.get(key);
      // Pinned wires are never ripped up; their shape is user-anchored.
      if (wire?.points?.some((p: any) => p.pin)) continue;
      if (!wire?.points?.length) continue;
      const ev = evaluatePathCost(wire.points, {
        obstacles,
        obstacleGrid,
        obstacleNearMap,
        obstacleOwners,
        wireNearMap: refineNearMap,
        occupancy,
        bounds: bounds as any,
        opts: opts as any,
        meta: metaFor(key),
        portAccess: env.portAccess,
      });
      const c = ev.feasible ? ev.cost : wire.cost;
      if (!c) continue;
      const badness =
        (c.hops || 0) * (opts.hopCost as number) +
        (c.nearBreakdown?.wire1 || 0) * ((opts.nearWirePenalty1 as number) || 0);
      if (badness > 0) candidates.push({ key, badness, evalCost: c });
    }
    if (!candidates.length) break;
    candidates.sort((a, b) => b.badness - a.badness || (a.key < b.key ? -1 : 1));
    // Rip ONE wire per iteration: ripping an interacting pair together just
    // reproduces the original mutual environment (deterministic search) and
    // rolls back; waves of single rips let each wire adapt to the others.
    const ripped = candidates.slice(0, 1).map((c) => c.key);
    const rippedSet = new Set(ripped);

    // "Before" uses the A-POSTERIORI cost (the at-routing-time cost may miss the
    // proximity later wires created) so the comparison with the rerouted cost is
    // like for like.
    const before = {
      hops: candidates[0].evalCost.hops || 0,
      near: candidates[0].evalCost.near || 0,
      turns: candidates[0].evalCost.turns || 0,
      length: candidates[0].evalCost.length || 0,
    };
    const saved = new Map(ripped.map((key) => [key, routedWires.get(key)]));

    replaceOccupancy(rebuildOccupancy(rippedSet));
    let failedRip = false;
    for (const { idx } of routingOrder) {
      const key = connectionKeys[idx];
      if (!rippedSet.has(key)) continue;
      const conn = connections[idx] as RouterConnection;
      const from = nodeMap.get(conn.from) as any;
      const to = nodeMap.get(conn.to) as any;
      if (!from || !to) {
        failedRip = true;
        break;
      }
      const rr = planWithBoundedSearch({
        from,
        to,
        meta: metaFor(key) as SearchMeta,
        prevPoints: null, // hysteresis off: these wires must be free to move
        searchBounds: null,
        deadline: deterministic ? Infinity : passDeadline,
      }) as any;
      if (!rr.points.length) {
        failedRip = true;
        break;
      }
      rr.key = key;
      routedWires.set(key, rr);
      landWire(rr.points, metaFor(key));
    }

    const after = failedRip ? null : aggregateOf(ripped);
    if (failedRip || !after || !lexBetter(after, before)) {
      for (const [key, wire] of saved) routedWires.set(key, wire);
      replaceOccupancy(rebuildOccupancy(null));
      break;
    }
  }

  if (refineIterations > 0) {
    costs.total = 0;
    costs.length = 0;
    costs.turns = 0;
    costs.hops = 0;
    costs.near = 0;
    nearBreakdown.wire1 = 0;
    nearBreakdown.wire2 = 0;
    nearBreakdown.obs1 = 0;
    nearBreakdown.obs2 = 0;
    for (const key of routedWires.keys()) {
      if (!dirtyConnections.has(key)) continue;
      const c = routedWires.get(key)?.cost;
      if (!c) continue;
      costs.total += c.total || 0;
      costs.length += c.length || 0;
      costs.turns += c.turns || 0;
      costs.hops += c.hops || 0;
      costs.near += c.near || 0;
      nearBreakdown.wire1 += c.nearBreakdown?.wire1 ?? 0;
      nearBreakdown.wire2 += c.nearBreakdown?.wire2 ?? 0;
      nearBreakdown.obs1 += c.nearBreakdown?.obs1 ?? 0;
      nearBreakdown.obs2 += c.nearBreakdown?.obs2 ?? 0;
    }
  }

  return {
    wires: routedWires,
    cost: costs,
    nearBreakdown,
    failures,
    settings: opts,
    durationMs: Date.now() - startTime,
  };
}
//=============================================================================
function connectionKey(
  conn:
    | RouterConnection
    | { key?: any; id?: any; from?: any; fromIndex?: any; to?: any; toIndex?: any },
  idx: number
) {
  if (conn.key) return String((conn as any).key);
  if ((conn as any).id) return String((conn as any).id);
  const fromIndex = (conn as any).fromIndex ?? 0;
  const toIndex = (conn as any).toIndex ?? 0;
  return `${(conn as any).from}:${fromIndex}->${(conn as any).to}:${toIndex}:${idx}`;
}
/**
 * Restricted A* window for one connection: the endpoints' bounding box plus a
 * fixed margin, clamped to the global bounds. State buffers scale with the window
 * area, not the diagram. A failed bounded search is widened once
 * (see planWithBoundedSearch).
 */
export const SEARCH_WINDOW_MARGIN_CELLS = 40;
/** Margin of the wider window a wall-clock search falls back to. */
const WIDE_SEARCH_WINDOW_MARGIN_CELLS = SEARCH_WINDOW_MARGIN_CELLS * 4;
/** Fair shares of the remaining wall-clock budget one search may use. */
const SEARCH_FAIR_SHARES = 4;
/** Smallest wall-clock slice of one search, while budget remains. */
const SEARCH_MIN_SLICE_MS = 10;
function computeSearchBounds(
  from: { x: number; y: number },
  to: { x: number; y: number },
  bounds: Bounds,
  margin = SEARCH_WINDOW_MARGIN_CELLS
): Bounds {
  return {
    minX: Math.max(bounds.minX, Math.min(from.x, to.x) - margin),
    minY: Math.max(bounds.minY, Math.min(from.y, to.y) - margin),
    maxX: Math.min(bounds.maxX, Math.max(from.x, to.x) + margin),
    maxY: Math.min(bounds.maxY, Math.max(from.y, to.y) + margin),
  };
}
//=============================================================================
function sameBounds(a: Bounds, b: Bounds) {
  return a.minX === b.minX && a.minY === b.minY && a.maxX === b.maxX && a.maxY === b.maxY;
}
//=============================================================================
function computeBounds(nodes: RouterNode[], obstacles: Obstacle[], padding: number): Bounds {
  let minX = Infinity;
  let minY = Infinity;
  let maxX = -Infinity;
  let maxY = -Infinity;
  nodes.forEach((node: any) => {
    minX = Math.min(minX, node.x);
    minY = Math.min(minY, node.y);
    maxX = Math.max(maxX, node.x);
    maxY = Math.max(maxY, node.y);
  });
  obstacles.forEach((obs: Obstacle) => {
    minX = Math.min(minX, obs.x0);
    minY = Math.min(minY, obs.y0);
    maxX = Math.max(maxX, obs.x1);
    maxY = Math.max(maxY, obs.y1);
  });
  if (!isFinite(minX)) {
    minX = 0;
    minY = 0;
    maxX = 0;
    maxY = 0;
  }
  return {
    minX: minX - padding,
    minY: minY - padding,
    maxX: maxX + padding,
    maxY: maxY + padding,
  };
}
//=============================================================================
type SearchMeta = {
  from: string | number;
  to: string | number;
  key: string;
  fromBlock?: string;
  toBlock?: string;
};
//=============================================================================
type SearchJob = {
  from: RouterNode;
  to: RouterNode;
  meta: SearchMeta;
  /** Previous route of the connection (route hysteresis), or null. */
  prevPoints: Point[] | null;
  /** Search window; null searches the whole bounds. */
  searchBounds: Bounds | null;
  /** Wall-clock time (ms) the search stops at; unused in deterministic mode. */
  deadline: number;
};
//=============================================================================
type SearchEnv = {
  index: SearchIndex;
  occupancy: Occupancy;
  obstacleNearMap: Uint8Array | null;
  wireNearMap: Uint8Array;
  bounds: Bounds;
  opts: any;
  scratch: SearchScratch;
  portAccess: PortAccess;
  /** 1 on the index cells that are keys of portAccess. */
  portAccessCells: Uint8Array;
};
//=============================================================================
type SearchScratch = {
  capacity: number;
  /** A state holds values of the current search when its stamp is `generation`. */
  generation: number;
  stamp: Uint32Array;
  gScore: Float64Array;
  bonusArr: Float64Array;
  cameFrom: Int32Array;
  lenArr: Int32Array;
  turnsArr: Int16Array;
  hopsArr: Int16Array;
  nearArr: Int32Array;
  wire1Arr: Int32Array;
  wire2Arr: Int32Array;
  obs1Arr: Int32Array;
  obs2Arr: Int32Array;
  heap: FrontierHeap;
};
/**
 * A* state buffers shared by the searches of one computeWireRoutes call. Nothing
 * is cleared between two searches: a stamp per state says whether its values
 * belong to the current one.
 */
function makeSearchScratch(): SearchScratch {
  return {
    capacity: 0,
    generation: 0,
    stamp: new Uint32Array(0),
    gScore: new Float64Array(0),
    bonusArr: new Float64Array(0),
    cameFrom: new Int32Array(0),
    lenArr: new Int32Array(0),
    turnsArr: new Int16Array(0),
    hopsArr: new Int16Array(0),
    nearArr: new Int32Array(0),
    wire1Arr: new Int32Array(0),
    wire2Arr: new Int32Array(0),
    obs1Arr: new Int32Array(0),
    obs2Arr: new Int32Array(0),
    heap: new FrontierHeap(),
  };
}
//=============================================================================
function beginSearch(scratch: SearchScratch, stateCount: number) {
  if (scratch.capacity < stateCount) {
    scratch.capacity = stateCount;
    scratch.generation = 0;
    scratch.stamp = new Uint32Array(stateCount);
    scratch.gScore = new Float64Array(stateCount);
    scratch.bonusArr = new Float64Array(stateCount);
    scratch.cameFrom = new Int32Array(stateCount);
    scratch.lenArr = new Int32Array(stateCount);
    scratch.turnsArr = new Int16Array(stateCount);
    scratch.hopsArr = new Int16Array(stateCount);
    scratch.nearArr = new Int32Array(stateCount);
    scratch.wire1Arr = new Int32Array(stateCount);
    scratch.wire2Arr = new Int32Array(stateCount);
    scratch.obs1Arr = new Int32Array(stateCount);
    scratch.obs2Arr = new Int32Array(stateCount);
  }
  scratch.generation += 1;
  scratch.heap.clear();
}
//=============================================================================
// Step vectors by direction index: right, left, down, up.
const DIR_DX = [1, -1, 0, 0];
const DIR_DY = [0, 0, 1, -1];
//=============================================================================
function ownedByEndpoint(owners: Set<string | number>, meta: SearchMeta) {
  return owners.has(meta.from) || owners.has(meta.to);
}
//=============================================================================
// A wire point of the connection's own net does not block or cost a hop.
function pointBlocksWire(info: OccupancyPointInfo | undefined, meta: SearchMeta) {
  if (!info || !info.occupied) return false;
  return !ownedByEndpoint(info.owners, meta) && !info.wireIds.has(meta.key);
}
//=============================================================================
// True when a wire of another net has a point at one of the offsets around (x, y).
function foreignWireNear(env: SearchEnv, meta: SearchMeta, x: number, y: number, offs: number[]) {
  const index = env.index;
  for (let i = 0; i < offs.length; i += 2) {
    const tx = x + offs[i];
    const ty = y + offs[i + 1];
    const cell = searchIndexCell(index, tx, ty);
    let info: OccupancyPointInfo | undefined;
    if (cell >= 0) {
      if ((index.flags[cell] & CELL_POINT) === 0) continue;
      info = index.pointInfo.get(cell);
    } else {
      // Outside the bounds the index has nothing: ask the occupancy itself.
      info = env.occupancy.points.get(`${tx},${ty}`);
    }
    if (!info || !info.wireIds) continue;
    if (info.owners && ownedByEndpoint(info.owners, meta)) continue;
    return true;
  }
  return false;
}
//=============================================================================
// True when a block other than the two endpoint blocks covers one of the offsets.
function foreignBlockNear(
  index: SearchIndex,
  x: number,
  y: number,
  offs: number[],
  friendA: number,
  friendB: number
) {
  for (let i = 0; i < offs.length; i += 2) {
    const cell = searchIndexCell(index, x + offs[i], y + offs[i + 1]);
    if (cell < 0) continue;
    const code = index.owner[cell];
    if (code !== 0 && code !== friendA && code !== friendB) return true;
  }
  return false;
}
//=============================================================================
/**
 * Cells each port is reached through: the one in front of it or, when a block covers that one,
 * the next two out. A wire of another net may not turn there: a corner on the first closes the
 * port, and one on the second bars the way across a wire passing the first.
 */
function buildPortAccess(
  nodeMap: Map<string | number, RouterNode>,
  connections: RouterConnection[],
  index: SearchIndex
) {
  const owners: PortAccess = new Map();
  const cells = new Uint8Array(index.width * index.height);
  const blocked = (x: number, y: number) => {
    const cell = searchIndexCell(index, x, y);
    return cell < 0 || index.owner[cell] !== 0;
  };
  const add = (nodeId: string | number, ids: Array<string | number>) => {
    const node = nodeMap.get(nodeId);
    const step = node ? dirToVector(node.dir) : null;
    if (!node || !step) return;
    let x = node.x + step.x;
    let y = node.y + step.y;
    let span = 1;
    if (blocked(x, y)) {
      x += step.x;
      y += step.y;
      span = 2;
      if (blocked(x, y)) return;
    }
    for (let k = 0; k < span; k += 1) {
      const cell = searchIndexCell(index, x + k * step.x, y + k * step.y);
      if (cell < 0) continue;
      const key = pointKeyInt(x + k * step.x, y + k * step.y);
      const list = owners.get(key) ?? [];
      for (const id of ids) if (!list.includes(id)) list.push(id);
      owners.set(key, list);
      cells[cell] = 1;
    }
  };
  // The wires of a source share its net: they may turn in front of the ports it feeds.
  for (const conn of connections) {
    add(conn.from, [conn.from]);
    add(conn.to, [conn.to, conn.from]);
  }
  return { owners, cells };
}
//=============================================================================
const POCKET_LIMIT_CELLS = 256;
/**
 * True when the cells a wire can walk from `seed` form a closed pocket that
 * holds none of the targets. The walk allows more than the search does (it
 * ignores edges and directions), so a closed pocket proves there is no path.
 */
function pocketClosed(
  env: SearchEnv,
  meta: SearchMeta,
  allowed: number[],
  seed: Point,
  targets: Point[]
) {
  const index = env.index;
  const isTarget = (x: number, y: number) => targets.some((t) => t.x === x && t.y === y);
  const seedCell = searchIndexCell(index, seed.x, seed.y);
  if (seedCell < 0 || isTarget(seed.x, seed.y)) return false;
  const seen = new Set<number>([seedCell]);
  const queue = [seedCell];
  for (let head = 0; head < queue.length; head += 1) {
    const cx = (queue[head] % index.width) + index.bounds.minX;
    const cy = Math.floor(queue[head] / index.width) + index.bounds.minY;
    for (let d = 0; d < 4; d += 1) {
      const nx = cx + DIR_DX[d];
      const ny = cy + DIR_DY[d];
      const cell = searchIndexCell(index, nx, ny);
      if (cell < 0 || seen.has(cell)) continue;
      if (isTarget(nx, ny)) return false;
      if (!allowed.includes(pointKeyInt(nx, ny))) {
        if (index.owner[cell] !== 0) continue;
        if ((index.flags[cell] & CELL_POINT) !== 0) {
          const info = index.pointInfo.get(cell);
          // A foreign wire is only crossed on a straight run, never on a corner.
          if (pointBlocksWire(info, meta) && !info?.vertical && !info?.horizontal) continue;
        }
      }
      seen.add(cell);
      queue.push(cell);
      if (queue.length >= POCKET_LIMIT_CELLS) return false;
    }
  }
  return true;
}
/**
 * True when one end of the connection is closed in: by blocks, or by the corner
 * of another wire right in front of the port. No search can then succeed, and
 * an A* would walk its whole window before giving up.
 */
function portSealed(env: SearchEnv, job: SearchJob) {
  const startDir = dirToVector(job.from.dir);
  const endDir = dirToVector(job.to.dir);
  if (!startDir || !endDir) return false;
  const start = { x: job.from.x, y: job.from.y };
  const end = { x: job.to.x, y: job.to.y };
  const startStep = { x: start.x + startDir.x, y: start.y + startDir.y };
  const endStep = { x: end.x + endDir.x, y: end.y + endDir.y };
  const allowed = [
    pointKeyInt(start.x, start.y),
    pointKeyInt(end.x, end.y),
    pointKeyInt(startStep.x, startStep.y),
    pointKeyInt(endStep.x, endStep.y),
  ];
  return (
    pocketClosed(env, job.meta, allowed, endStep, [start, startStep]) ||
    pocketClosed(env, job.meta, allowed, startStep, [end, endStep])
  );
}
/**
 * A* search of one connection over (cell, direction, hop lock) states. The cost
 * of a step is the one evaluatePathCost replays (cost.ts); the search reads the
 * cell index of the pass, so a step builds no key and allocates nothing.
 */
function planSingleConnection(env: SearchEnv, job: SearchJob) {
  const { index, occupancy, obstacleNearMap, wireNearMap, bounds, opts, scratch } = env;
  const { from, to, meta, prevPoints } = job;
  const startDir = dirToVector(from.dir);
  const endDir = dirToVector(to.dir);
  if (!startDir || !endDir) return makeEmptyResult('bad_direction');

  const start = { x: from.x, y: from.y };
  const end = { x: to.x, y: to.y };
  const startStepX = start.x + startDir.x;
  const startStepY = start.y + startDir.y;
  // The last step enters the port against the direction the port faces.
  const endStepX = end.x + endDir.x;
  const endStepY = end.y + endDir.y;
  const startDirIdx = dirIndex(dirKey(startDir));
  const endDirIdx = dirIndex(dirKey({ x: -endDir.x, y: -endDir.y }));
  // Cells around the two ports are never blocked.
  const allowStart = pointKeyInt(start.x, start.y);
  const allowEnd = pointKeyInt(end.x, end.y);
  const allowStartStep = pointKeyInt(startStepX, startStepY);
  const allowEndStep = pointKeyInt(endStepX, endStepY);

  // State space runs on the (possibly restricted) search window; the cell index
  // and the near-maps stay on the GLOBAL bounds they were built with.
  const sB: Bounds = job.searchBounds ?? bounds;
  const inWindow = (p: Point) =>
    p.x >= sB.minX && p.x <= sB.maxX && p.y >= sB.minY && p.y <= sB.maxY;
  if (!inWindow(start) || !inWindow(end)) return makeEmptyResult('no_path');
  const gridW = sB.maxX - sB.minX + 1;
  const gridH = sB.maxY - sB.minY + 1;
  beginSearch(scratch, gridW * gridH * 8);
  const {
    stamp,
    gScore,
    bonusArr,
    cameFrom,
    lenArr,
    turnsArr,
    hopsArr,
    nearArr,
    wire1Arr,
    wire2Arr,
    obs1Arr,
    obs2Arr,
    heap,
  } = scratch;
  const generation = scratch.generation;
  const indexW = index.width;
  // Cell-index number of the window's first cell, and step to each neighbour.
  const indexBase = (sB.minY - bounds.minY) * indexW + (sB.minX - bounds.minX);
  const indexStep = [1, -1, indexW, -indexW];
  const flags = index.flags;
  const owner = index.owner;

  const lengthCost = opts.lengthCost as number;
  const turnCost = opts.turnCost as number;
  const hopCost = opts.hopCost as number;
  const nearWire1 = opts.nearWirePenalty1 as number;
  const nearWire2 = opts.nearWirePenalty2 as number;
  const nearObstacle1 = opts.nearObstaclePenalty1 as number;
  const nearObstacle2 = opts.nearObstaclePenalty2 as number;
  // Blocks of the two endpoints are not obstacles to keep away from.
  const friendA = (meta.fromBlock && index.ownerCodes.get(meta.fromBlock)) || -1;
  const friendB = (meta.toBlock && index.ownerCodes.get(meta.toBlock)) || -1;
  const hasFriends = Boolean(meta.fromBlock) || Boolean(meta.toBlock);

  // Route hysteresis: edges of the previous route earn a small discount so
  // equal-quality alternatives resolve toward the old shape. The heuristic is
  // scaled down to stay admissible (each step may cost as little as
  // lengthCost - reuseBonus).
  const reuseBonus = prevPoints && prevPoints.length > 1 ? Number(opts.reuseBonus ?? 0) : 0;
  let prevEdges: Set<number> | null = null;
  if (reuseBonus > 0 && prevPoints) {
    prevEdges = new Set<number>();
    for (let i = 1; i < prevPoints.length; i += 1) {
      const a = prevPoints[i - 1];
      const b = prevPoints[i];
      // Unit edges only, numbered like the edges of the cell index.
      if (a.x === b.x) {
        const y0 = a.y < b.y ? a.y : b.y;
        const cell = searchIndexCell(index, a.x, y0);
        if (Math.abs(a.y - b.y) === 1 && cell >= 0) prevEdges.add(cell * 2 + 1);
      } else {
        const x0 = a.x < b.x ? a.x : b.x;
        const cell = searchIndexCell(index, x0, a.y);
        if (Math.abs(a.x - b.x) === 1 && cell >= 0) prevEdges.add(cell * 2);
      }
    }
  }
  const hFactor = reuseBonus > 0 ? Math.max(0, 1 - reuseBonus) : 1;

  const startIndex = stateIndex((start.y - sB.minY) * gridW + (start.x - sB.minX), startDirIdx, 0);
  stamp[startIndex] = generation;
  gScore[startIndex] = 0;
  bonusArr[startIndex] = 0;
  cameFrom[startIndex] = -1;
  lenArr[startIndex] = 0;
  turnsArr[startIndex] = 0;
  hopsArr[startIndex] = 0;
  nearArr[startIndex] = 0;
  wire1Arr[startIndex] = 0;
  wire2Arr[startIndex] = 0;
  obs1Arr[startIndex] = 0;
  obs2Arr[startIndex] = 0;
  heap.push(startIndex, 0, heuristic(start, end) * hFactor);

  // Deterministic mode replaces the wall-clock cap with an expansion cap so
  // results are machine-independent (parity/golden tests).
  const deterministic = !!opts.deterministic;
  const maxExpansions = opts.maxExpansions ?? 400000;
  let expansions = 0;
  let timedOut = false;
  const here = { x: 0, y: 0 };

  while (heap.pop()) {
    expansions += 1;
    if (deterministic) {
      if (expansions > maxExpansions) {
        timedOut = true;
        break;
      }
    } else if ((expansions & 127) === 0 && Date.now() > job.deadline) {
      timedOut = true;
      break;
    }
    const curIdx = heap.topState;
    const cell = curIdx >> 3;
    const dir = (curIdx >> 1) & 3;
    const hopLock = curIdx & 1;
    const cellX = cell % gridW;
    const cellY = (cell - cellX) / gridW;
    const x = cellX + sB.minX;
    const y = cellY + sB.minY;
    if (x === end.x && y === end.y && dir === endDirIdx) {
      return buildResultFromArrays(
        curIdx,
        cameFrom,
        {
          totalArr: gScore,
          lenArr,
          turnsArr,
          hopsArr,
          nearArr,
          wire1Arr,
          wire2Arr,
          obs1Arr,
          obs2Arr,
        },
        sB.minX,
        sB.minY,
        gridW,
        opts
      );
    }
    // A cheaper way to this state was found after this entry was pushed, and
    // the state was expanded from it: nothing left to do here.
    if (heap.topCost > gScore[curIdx]) continue;

    const curCell = indexBase + cellY * indexW + cellX;
    const curKey = pointKeyInt(x, y);
    const curAllowed =
      curKey === allowStart ||
      curKey === allowEnd ||
      curKey === allowStartStep ||
      curKey === allowEndStep;
    const atStart = x === start.x && y === start.y;
    // A port of another net is reached through this cell: no corner on it.
    const turnBarred =
      env.portAccessCells[curCell] !== 0 && portAccessBarred(env.portAccess, curKey, meta);
    const curLength = lenArr[curIdx];
    const curTurns = turnsArr[curIdx];
    const curHops = hopsArr[curIdx];
    const curNear = nearArr[curIdx];
    const curBonus = reuseBonus > 0 ? bonusArr[curIdx] : 0;

    for (let d = 0; d < 4; d += 1) {
      // A hop is crossed straight, and a wire leaves its port straight.
      if (d !== dir && (hopLock > 0 || atStart || turnBarred)) continue;
      const nx = x + DIR_DX[d];
      const ny = y + DIR_DY[d];
      if (nx < sB.minX || nx > sB.maxX || ny < sB.minY || ny > sB.maxY) continue;
      // The port is only entered from the cell in front of it.
      if (nx === end.x && ny === end.y && (d !== endDirIdx || x !== endStepX || y !== endStepY))
        continue;
      const nextCell = curCell + indexStep[d];
      const nextKey = pointKeyInt(nx, ny);
      const nextAllowed =
        nextKey === allowStart ||
        nextKey === allowEnd ||
        nextKey === allowStartStep ||
        nextKey === allowEndStep;
      if (!nextAllowed && owner[nextCell] !== 0) continue;

      // Edge to the neighbour: stored on its left or upper cell.
      const edgeCell = d === 0 || d === 2 ? curCell : nextCell;
      const edgeBit = d < 2 ? CELL_EDGE_H : CELL_EDGE_V;
      const edgeUsed = (flags[edgeCell] & edgeBit) !== 0;
      const edgeId = edgeCell * 2 + (d < 2 ? 0 : 1);
      if (edgeUsed && !curAllowed && !nextAllowed) {
        // Running along the wire of another net is not allowed.
        const owners = index.edgeOwners.get(edgeId);
        if (owners && !ownedByEndpoint(owners, meta) && !owners.has(meta.key)) continue;
      }

      let nextHopLock = 0;
      let hops = curHops;
      if (!nextAllowed && (flags[nextCell] & CELL_POINT) !== 0) {
        const info = index.pointInfo.get(nextCell);
        if (pointBlocksWire(info, meta)) {
          // A foreign wire is crossed at a right angle, on a straight run only.
          if (!(d < 2 ? info?.vertical : info?.horizontal)) continue;
          nextHopLock = 1;
          if (hopCost) hops += 1;
        }
      }

      let portTurn = 0;
      let junction = 0;
      let turns = curTurns;
      if (d !== dir && turnCost) {
        turns += 1;
        if (turnCost > 0) {
          here.x = x;
          here.y = y;
          portTurn = nearPortTurnPenalty(here, start, end, opts);
          if ((flags[curCell] & CELL_POINT) !== 0)
            junction = sharedJunctionPenalty(here, dir, d, occupancy, meta, opts);
        }
      }

      // Proximity of the neighbour cell to foreign wires and blocks.
      let wire1 = 0;
      let wire2 = 0;
      const wireCode = wireNearMap[nextCell];
      if (wireCode !== 0) {
        if (wireCode === 1 && foreignWireNear(env, meta, nx, ny, NEAR_1_OFFSETS)) wire1 = 1;
        if (wire1 === 0 && foreignWireNear(env, meta, nx, ny, NEAR_2_OFFSETS)) wire2 = 1;
      }
      let obs1 = 0;
      let obs2 = 0;
      const obstacleCode = obstacleNearMap ? obstacleNearMap[nextCell] : 0;
      if (obstacleCode !== 0) {
        if (!hasFriends) {
          obs1 = obstacleCode === 1 ? 1 : 0;
          obs2 = obstacleCode === 2 ? 1 : 0;
        } else if (foreignBlockNear(index, nx, ny, NEAR_1_OFFSETS, friendA, friendB)) obs1 = 1;
        else if (foreignBlockNear(index, nx, ny, NEAR_2_OFFSETS, friendA, friendB)) obs2 = 1;
      }
      const nearCost =
        wire1 * nearWire1 +
        wire2 * nearWire2 +
        obs1 * nearObstacle1 +
        obs2 * nearObstacle2 +
        junction +
        portTurn;

      const length = curLength + (edgeUsed ? 0 : 1);
      const near = curNear + (nearCost || 0);
      const total = length * lengthCost + turns * turnCost + hops * hopCost + near;

      // gScore holds the DISCOUNTED total (true total minus accumulated
      // reuse bonuses); the component stats stay clean so the final cost is
      // recomputed from them in buildResultFromArrays.
      const bonus = curBonus + (prevEdges && prevEdges.has(edgeId) ? reuseBonus : 0);
      const tentative = total - bonus;
      const nextIdx = stateIndex(cell + DIR_DX[d] + DIR_DY[d] * gridW, d, nextHopLock);
      if (stamp[nextIdx] === generation && !(tentative < gScore[nextIdx])) continue;
      stamp[nextIdx] = generation;
      cameFrom[nextIdx] = curIdx;
      gScore[nextIdx] = tentative;
      bonusArr[nextIdx] = bonus;
      lenArr[nextIdx] = length;
      turnsArr[nextIdx] = turns;
      hopsArr[nextIdx] = hops;
      nearArr[nextIdx] = near;
      wire1Arr[nextIdx] = wire1Arr[curIdx] + wire1;
      wire2Arr[nextIdx] = wire2Arr[curIdx] + wire2;
      obs1Arr[nextIdx] = obs1Arr[curIdx] + obs1;
      obs2Arr[nextIdx] = obs2Arr[curIdx] + obs2;
      heap.push(
        nextIdx,
        tentative,
        tentative + (Math.abs(nx - end.x) + Math.abs(ny - end.y)) * hFactor
      );
    }
  }

  return makeEmptyResult(timedOut ? 'timeout' : 'no_path');
}
export function buildResultFromArrays(
  endIdx: number,
  cameFrom: any,
  statsArrays: any,
  minX: number,
  minY: number,
  gridW: number,
  opts: any = null
) {
  const path: any[] = [];
  let currentIdx = endIdx;
  while (currentIdx >= 0) {
    const state = decodeState(currentIdx, minX, minY, gridW);
    path.push({ x: state.x, y: state.y });
    currentIdx = cameFrom[currentIdx];
  }
  path.reverse();
  const stats = {
    total: statsArrays.totalArr ? statsArrays.totalArr[endIdx] : 0,
    length: statsArrays.lenArr[endIdx] ?? 0,
    turns: statsArrays.turnsArr[endIdx] ?? 0,
    hops: statsArrays.hopsArr[endIdx] ?? 0,
    near: statsArrays.nearArr[endIdx] ?? 0,
    nearBreakdown: {
      wire1: statsArrays.wire1Arr[endIdx] ?? 0,
      wire2: statsArrays.wire2Arr[endIdx] ?? 0,
      obs1: statsArrays.obs1Arr[endIdx] ?? 0,
      obs2: statsArrays.obs2Arr[endIdx] ?? 0,
    },
  };
  if (opts) {
    // TRUE total from clean components; gScore may hold a discounted value
    // when route hysteresis was active during the search.
    stats.total =
      stats.length * (Number(opts.lengthCost) || 0) +
      stats.turns * (Number(opts.turnCost) || 0) +
      stats.hops * (Number(opts.hopCost) || 0) +
      stats.near;
  } else {
    stats.total = stats.total || stats.length + stats.turns + stats.hops + stats.near;
  }
  return { points: path, cost: stats };
}
//=============================================================================
function makeEmptyResult(reason: string) {
  return { points: [], cost: { total: 0, length: 0, turns: 0, hops: 0, near: 0 }, reason };
}
//=============================================================================
function heuristic(point: any, end: any) {
  return Math.abs(point.x - end.x) + Math.abs(point.y - end.y);
}
//=============================================================================
function dirToVector(dir: any) {
  if (!dir) return null;
  if (dir === 'right' || dir === 0) return { x: 1, y: 0 };
  if (dir === 'left' || dir === 180) return { x: -1, y: 0 };
  if (dir === 'down' || dir === 90) return { x: 0, y: 1 };
  if (dir === 'up' || dir === 270) return { x: 0, y: -1 };
  return null;
}
//=============================================================================
function dirKey(dir: any) {
  if (dir.x === 1 && dir.y === 0) return 'r';
  if (dir.x === -1 && dir.y === 0) return 'l';
  if (dir.x === 0 && dir.y === 1) return 'd';
  if (dir.x === 0 && dir.y === -1) return 'u';
  return '';
}
//=============================================================================
function dirIndex(key: any) {
  if (key === 'r') return 0;
  if (key === 'l') return 1;
  if (key === 'd') return 2;
  if (key === 'u') return 3;
  return 0;
}
export function stateIndex(cell: number, dirIdx: number, hopLock: number) {
  return (cell * 4 + dirIdx) * 2 + hopLock;
}
export function decodeState(idx: number, minX: number, minY: number, gridW: number) {
  const cell = Math.floor(idx / 8);
  const rem = idx - cell * 8;
  const dir = Math.floor(rem / 2);
  const hopLock = rem % 2;
  const x = (cell % gridW) + minX;
  const y = Math.floor(cell / gridW) + minY;
  return { x, y, dir, hopLock };
}
/**
 * Search padding around the diagram bounds, in grid cells. Optimal detours stay
 * close to the bounding box, so the padding is capped: a canvas-proportional
 * padding inflated the A* state space by an order of magnitude on large diagrams.
 */
export function computeSearchPadding(width: number, height: number) {
  return Math.max(20, Math.min(40, Math.ceil(Math.max(width, height) / GRID_SIZE) + 5));
}
//=============================================================================
export function routeAllConnections(
  state: any,
  width: number,
  height: number,
  _offset = { x: 0, y: 0 },
  timeLimitMs?: number
) {
  const { nodes, connections, obstacles } = buildRouter2Input(state);
  const settings = {
    maxTimeMs: timeLimitMs ?? 400,
    incremental: false,
    fullOptimize: true,
    searchPadding: computeSearchPadding(width, height),
    nearObstaclePenalty1: 2,
    nearObstaclePenalty2: 0,
    nearWirePenalty1: 3,
    nearWirePenalty2: 1,
  };
  const result = computeWireRoutes({ nodes, connections, obstacles, settings });
  if (typeof window !== 'undefined') {
    const quality = analyzeResultWireQuality(connections, result.wires);
    (window as any).__routerLast = {
      nodes,
      connections,
      obstacles,
      result,
      settings,
      stats: {
        nodes: nodes.length,
        connections: connections.length,
        prevWires: 0,
        dirty: connections.length,
        changed: connections.length,
        quality,
      },
    };
  }
  return applyRouter2Result(state, connections, result);
}
//=============================================================================
export function routeDirtyConnections(
  state: any,
  width: number,
  height: number,
  _offset = { x: 0, y: 0 },
  dirtySet: any,
  timeLimitMs?: number
) {
  const expandedDirtySet = expandDirtySet(state, dirtySet);
  const { nodes, connections, obstacles, prevSolution } = buildRouter2Input(
    state,
    expandedDirtySet
  );
  const changedConnections = new Set(
    connections.filter((conn: any) => expandedDirtySet.has(conn.__ref)).map((conn: any) => conn.key)
  );
  const settings = {
    maxTimeMs: timeLimitMs ?? 400,
    incremental: true,
    fullOptimize: false,
    changedConnections: Array.from(changedConnections),
    searchPadding: computeSearchPadding(width, height),
    nearObstaclePenalty1: 2,
    nearObstaclePenalty2: 0,
    nearWirePenalty1: 3,
    nearWirePenalty2: 1,
  };
  const result = computeWireRoutes({ nodes, connections, obstacles, prevSolution, settings });
  if (typeof window !== 'undefined') {
    const quality = analyzeResultWireQuality(connections, result.wires);
    const prevCount = prevSolution?.wires
      ? prevSolution.wires instanceof Map
        ? prevSolution.wires.size
        : Object.keys(prevSolution.wires).length
      : 0;
    (window as any).__routerLast = {
      nodes,
      connections,
      obstacles,
      result,
      settings,
      stats: {
        nodes: nodes.length,
        connections: connections.length,
        prevWires: prevCount,
        dirty: dirtySet?.size ?? 0,
        changed: changedConnections.size,
        quality,
      },
    };
  }
  return applyRouter2Result(state, connections, result);
}
//=============================================================================
function expandDirtySet(state: any, dirtySet: any): Set<any> {
  const base = new Set<any>(dirtySet || []);
  if (!base.size || !Array.isArray(state?.connections)) return base;

  const sourceKeys = new Set();
  const targetKeys = new Set();
  base.forEach((conn: any) => {
    sourceKeys.add(`${conn.from}:${conn.fromIndex ?? 0}`);
    targetKeys.add(`${conn.to}:${conn.toIndex ?? 0}`);
  });

  state.connections.forEach((conn: any) => {
    const fromKey = `${conn.from}:${conn.fromIndex ?? 0}`;
    const toKey = `${conn.to}:${conn.toIndex ?? 0}`;
    if (sourceKeys.has(fromKey) || targetKeys.has(toKey)) {
      base.add(conn);
    }
  });
  return base;
}
//=============================================================================
// compatibility alias (old name)
export const routeConnections2 = computeWireRoutes;
//=============================================================================
