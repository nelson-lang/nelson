//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// Open list of the A* search. Entries are kept in typed arrays, so a push or a
// pop allocates nothing. Pop order is the one of MinHeap: lowest `f` first, ties
// by insertion order.
//=============================================================================
export class FrontierHeap {
  private f: Float64Array;
  private cost: Float64Array;
  private state: Int32Array;
  private order: Uint32Array;
  private count = 0;
  private pushes = 0;
  /** State of the entry removed by the last pop(). */
  topState = -1;
  /** Path cost the entry removed by the last pop() was pushed with. */
  topCost = 0;
  //=============================================================================
  constructor(capacity = 1024) {
    const size = Math.max(16, capacity);
    this.f = new Float64Array(size);
    this.cost = new Float64Array(size);
    this.state = new Int32Array(size);
    this.order = new Uint32Array(size);
  }
  //=============================================================================
  size(): number {
    return this.count;
  }
  //=============================================================================
  clear(): void {
    this.count = 0;
    this.pushes = 0;
  }
  //=============================================================================
  push(state: number, cost: number, f: number): void {
    if (this.count === this.f.length) this.grow();
    const order = this.pushes++;
    let i = this.count++;
    // The new entry is the latest pushed, so it only rises above a strictly larger f.
    while (i > 0) {
      const parent = (i - 1) >> 1;
      if (!(f < this.f[parent])) break;
      this.copy(parent, i);
      i = parent;
    }
    this.f[i] = f;
    this.cost[i] = cost;
    this.state[i] = state;
    this.order[i] = order;
  }
  //=============================================================================
  /** Removes the first entry into topState / topCost. False when empty. */
  pop(): boolean {
    if (this.count === 0) return false;
    this.topState = this.state[0];
    this.topCost = this.cost[0];
    const last = --this.count;
    if (last === 0) return true;
    const f = this.f[last];
    const cost = this.cost[last];
    const state = this.state[last];
    const order = this.order[last];
    let i = 0;
    for (;;) {
      const left = i * 2 + 1;
      if (left >= last) break;
      const right = left + 1;
      let child = left;
      if (right < last && this.before(right, left)) child = right;
      const cf = this.f[child];
      if (!(cf !== f ? cf < f : this.order[child] < order)) break;
      this.copy(child, i);
      i = child;
    }
    this.f[i] = f;
    this.cost[i] = cost;
    this.state[i] = state;
    this.order[i] = order;
    return true;
  }
  //=============================================================================
  private before(a: number, b: number): boolean {
    const fa = this.f[a];
    const fb = this.f[b];
    return fa !== fb ? fa < fb : this.order[a] < this.order[b];
  }
  //=============================================================================
  private copy(from: number, to: number): void {
    this.f[to] = this.f[from];
    this.cost[to] = this.cost[from];
    this.state[to] = this.state[from];
    this.order[to] = this.order[from];
  }
  //=============================================================================
  private grow(): void {
    const size = this.f.length * 2;
    const f = new Float64Array(size);
    f.set(this.f);
    this.f = f;
    const cost = new Float64Array(size);
    cost.set(this.cost);
    this.cost = cost;
    const state = new Int32Array(size);
    state.set(this.state);
    this.state = state;
    const order = new Uint32Array(size);
    order.set(this.order);
    this.order = order;
  }
}
//=============================================================================
