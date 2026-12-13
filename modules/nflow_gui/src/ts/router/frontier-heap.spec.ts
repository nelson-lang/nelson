//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { FrontierHeap } from './frontier-heap.js';
import { MinHeap } from '../data-structures/min-heap.js';
//=============================================================================
// Small fixed generator: the same sequence on every run.
function makeRandom(seed: number) {
  let s = seed >>> 0;
  return () => {
    s = (Math.imul(s, 1664525) + 1013904223) >>> 0;
    return s / 4294967296;
  };
}
//=============================================================================
describe('FrontierHeap', () => {
  test('pop on an empty heap returns false', () => {
    const heap = new FrontierHeap();
    expect(heap.size()).toBe(0);
    expect(heap.pop()).toBe(false);
  });

  test('pops the lowest f first and returns the pushed state and cost', () => {
    const heap = new FrontierHeap();
    heap.push(7, 1.5, 9);
    heap.push(3, 0.5, 2);
    heap.push(5, 4, 6);
    expect(heap.size()).toBe(3);
    const seen: Array<[number, number]> = [];
    while (heap.pop()) seen.push([heap.topState, heap.topCost]);
    expect(seen).toEqual([
      [3, 0.5],
      [5, 4],
      [7, 1.5],
    ]);
    expect(heap.size()).toBe(0);
  });

  test('equal f values leave in insertion order', () => {
    const heap = new FrontierHeap();
    for (let state = 0; state < 40; state += 1) heap.push(state, 0, 5);
    const seen: number[] = [];
    while (heap.pop()) seen.push(heap.topState);
    expect(seen).toEqual(Array.from({ length: 40 }, (_, i) => i));
  });

  test('grows past its first capacity', () => {
    const heap = new FrontierHeap(16);
    for (let state = 0; state < 500; state += 1) heap.push(state, state, 500 - state);
    expect(heap.size()).toBe(500);
    const seen: number[] = [];
    while (heap.pop()) seen.push(heap.topState);
    expect(seen).toEqual(Array.from({ length: 500 }, (_, i) => 499 - i));
  });

  test('clear empties the heap and restarts the insertion order', () => {
    const heap = new FrontierHeap();
    heap.push(1, 0, 3);
    heap.push(2, 0, 3);
    heap.clear();
    expect(heap.size()).toBe(0);
    heap.push(8, 0, 1);
    heap.push(9, 0, 1);
    expect(heap.pop()).toBe(true);
    expect(heap.topState).toBe(8);
  });

  test('same pop order as MinHeap on mixed pushes and pops with many ties', () => {
    const random = makeRandom(20241213);
    const heap = new FrontierHeap(16);
    const reference = new MinHeap<{ idx: number; f: number }>();
    const got: number[] = [];
    const expected: number[] = [];
    for (let step = 0; step < 5000; step += 1) {
      if (reference.size() > 0 && random() < 0.4) {
        expected.push(reference.pop().idx);
        heap.pop();
        got.push(heap.topState);
      } else {
        // Few distinct f values, so most comparisons are ties.
        const f = Math.floor(random() * 12) * 0.5;
        reference.push({ idx: step, f });
        heap.push(step, step, f);
      }
    }
    while (reference.size() > 0) {
      expected.push(reference.pop().idx);
      heap.pop();
      got.push(heap.topState);
    }
    expect(heap.size()).toBe(0);
    expect(got).toEqual(expected);
  });
});
//=============================================================================
