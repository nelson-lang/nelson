//=============================================================================
// Copyright (c) 2024-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// For-each authoring in the subsystem inspector: the Iterations
// and Partition-input-ports fields read from / write to params.forEach, and
// clearing the iterations (<= 1) reverts the block to an ordinary subsystem.
import { describe, it, expect, vi, beforeEach } from 'vitest';
import { renderSubsystem } from './subsystem.js';
//=============================================================================
const makeDeps = () => {
  const inspectorBody = document.createElement('div');
  document.body.appendChild(inspectorBody);
  return {
    inspectorBody,
    callUpdate: vi.fn(),
    callResize: vi.fn(),
    renderInspector: vi.fn(),
    signalDiagramChanged: vi.fn(),
  } as never as Parameters<typeof renderSubsystem>[1];
};
//=============================================================================
const makeBlock = (params: Record<string, unknown> = {}) =>
  ({
    type: 'SubSystem',
    params: {
      subsystem: {
        blocks: [
          { id: 'in1', type: 'Inport', params: { Port: 1 } },
          { id: 'in2', type: 'Inport', params: { Port: 2 } },
          { id: 'out1', type: 'Outport', params: { Port: 1 } },
        ],
        connections: [],
      },
      ...params,
    },
  } as never);
//=============================================================================
const bodyOf = (deps: unknown) => (deps as { inspectorBody: HTMLElement }).inspectorBody;
const updatesOf = (deps: unknown) => (deps as { callUpdate: ReturnType<typeof vi.fn> }).callUpdate;
describe('subsystem for-each inspector', () => {
  beforeEach(() => {
    document.body.innerHTML = '';
  });

  it('pre-fills the fields from an existing params.forEach', () => {
    const deps = makeDeps();
    const block = makeBlock({ forEach: { numIterations: 4, partition: [0, 2] } });
    renderSubsystem(block, deps);
    const body = bodyOf(deps);
    const iter = body.querySelector<HTMLInputElement>('[data-inspector-foreach-iterations]');
    const part = body.querySelector<HTMLInputElement>('[data-inspector-foreach-partition]');
    expect(iter?.value).toBe('4');
    expect(part?.value).toBe('0, 2');
  });

  it('writes params.forEach when iterations and partition are edited', () => {
    const deps = makeDeps();
    const block = makeBlock();
    renderSubsystem(block, deps);
    const body = bodyOf(deps);
    const iter = body.querySelector<HTMLInputElement>('[data-inspector-foreach-iterations]')!;
    const part = body.querySelector<HTMLInputElement>('[data-inspector-foreach-partition]')!;
    iter.value = '3';
    iter.dispatchEvent(new Event('input'));
    part.value = '0';
    part.dispatchEvent(new Event('input'));
    expect((block as { params: { forEach?: unknown } }).params.forEach).toEqual({
      numIterations: 3,
      partition: [0],
    });
    expect(updatesOf(deps)).toHaveBeenCalled();
  });

  it('removes params.forEach when iterations drops to 1 (ordinary subsystem)', () => {
    const deps = makeDeps();
    const block = makeBlock({ forEach: { numIterations: 2, partition: [0] } });
    renderSubsystem(block, deps);
    const body = bodyOf(deps);
    const iter = body.querySelector<HTMLInputElement>('[data-inspector-foreach-iterations]')!;
    iter.value = '1';
    iter.dispatchEvent(new Event('input'));
    expect((block as { params: Record<string, unknown> }).params.forEach).toBeUndefined();
  });
});
//=============================================================================
describe('subsystem mask-parameters inspector', () => {
  beforeEach(() => {
    document.body.innerHTML = '';
  });
  const paramsOf = (block: unknown) => (block as { params: Record<string, unknown> }).params;
  const editMask = (parameters: unknown[]) => ({ parameters });
  const edit = (name: string, value: unknown) => ({
    name,
    prompt: name,
    type: 'edit',
    evaluate: true,
    tunable: true,
    value,
  });
  const type = (input: HTMLInputElement, text: string) => {
    input.value = text;
    input.dispatchEvent(new Event('input'));
  };

  it('has no mask parameter list when the block is not masked', () => {
    const deps = makeDeps();
    renderSubsystem(makeBlock(), deps);
    expect(bodyOf(deps).querySelector('[data-inspector-mask-rows]')).toBeNull();
    expect(bodyOf(deps).querySelector('[data-inspector-mask-add]')).toBeNull();
  });

  it('renders one row per existing mask parameter', () => {
    const deps = makeDeps();
    const block = makeBlock({ mask: editMask([edit('K', 5), edit('Ti', 0.2)]) });
    renderSubsystem(block, deps);
    const rows = bodyOf(deps).querySelectorAll('.mask-param-row');
    expect(rows.length).toBe(2);
    const names = Array.from(
      bodyOf(deps).querySelectorAll<HTMLInputElement>('.mask-param-name')
    ).map((i) => i.value);
    expect(names).toEqual(['K', 'Ti']);
    const values = Array.from(
      bodyOf(deps).querySelectorAll<HTMLInputElement>('.mask-param-value')
    ).map((i) => i.value);
    expect(values).toEqual(['5', '0.2']);
  });

  it('adds evaluated edit parameters to params.mask.parameters (number or text)', () => {
    const deps = makeDeps();
    const block = makeBlock({ mask: editMask([]) });
    renderSubsystem(block, deps);
    const body = bodyOf(deps);
    const add = body.querySelector<HTMLButtonElement>('[data-inspector-mask-add]')!;
    add.click();
    add.click();
    const rows = body.querySelectorAll('.mask-param-row');
    type(rows[0].querySelector<HTMLInputElement>('.mask-param-name')!, 'Kp');
    type(rows[0].querySelector<HTMLInputElement>('.mask-param-value')!, '2.5');
    type(rows[1].querySelector<HTMLInputElement>('.mask-param-name')!, 'w');
    type(rows[1].querySelector<HTMLInputElement>('.mask-param-value')!, '2*pi');
    expect(paramsOf(block).mask).toEqual({ parameters: [edit('Kp', 2.5), edit('w', '2*pi')] });
    expect(updatesOf(deps)).toHaveBeenCalled();
  });

  it('removes a parameter and keeps the mask when the last row goes', () => {
    const deps = makeDeps();
    const block = makeBlock({ mask: editMask([edit('K', 5)]) });
    renderSubsystem(block, deps);
    const body = bodyOf(deps);
    body.querySelector<HTMLButtonElement>('.mask-param-remove')!.click();
    expect(paramsOf(block).mask).toEqual({ parameters: [] });
  });

  it('round-trips a mask: edits keep the fields the editor does not show', () => {
    const deps = makeDeps();
    const mask = {
      type: 'Controller',
      description: 'PI controller',
      initialization: 'Kc = K;',
      display: 'disp(K)',
      parameters: [
        { name: 'K', prompt: 'Gain', type: 'edit', evaluate: true, tunable: false, value: 5 },
        { name: 'mode', prompt: 'mode', type: 'popup', options: ['a', 'b'], value: 'a' },
        { name: 'v', prompt: 'v', type: 'edit', evaluate: true, tunable: true, value: [1, 2] },
      ],
    };
    const block = makeBlock({ mask: JSON.parse(JSON.stringify(mask)) });
    renderSubsystem(block, deps);
    const body = bodyOf(deps);
    const rows = body.querySelectorAll('.mask-param-row');
    expect(rows.length).toBe(3);
    // Editing the first value keeps the other parameters (and their values) as
    // they were; the custom prompt of K stays, the prompt of 'mode' follows its
    // new name.
    type(rows[0].querySelector<HTMLInputElement>('.mask-param-value')!, '7');
    type(rows[1].querySelector<HTMLInputElement>('.mask-param-name')!, 'kind');
    expect(paramsOf(block).mask).toEqual({
      ...mask,
      parameters: [
        { ...mask.parameters[0], value: 7 },
        { ...mask.parameters[1], name: 'kind', prompt: 'kind' },
        mask.parameters[2],
      ],
    });
    // A rendered value of the edited mask reads back the same.
    const again = makeDeps();
    renderSubsystem(block, again);
    const values = Array.from(
      bodyOf(again).querySelectorAll<HTMLInputElement>('.mask-param-value')
    ).map((i) => i.value);
    expect(values).toEqual(['7', 'a', '[1,2]']);
  });
});
//=============================================================================
