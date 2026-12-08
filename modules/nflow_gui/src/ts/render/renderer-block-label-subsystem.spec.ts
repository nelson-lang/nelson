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
import { applySubsystemBlockLabel } from './block/renderer-block-label-subsystem';
import * as FieldNames from '../FieldNames.js';
//=============================================================================
const ns = 'http://www.w3.org/2000/svg';
const makeGroup = () => document.createElementNS(ns, 'g');
const makeEl = (tag: string, cls: string) => {
  const el = document.createElementNS(ns, tag);
  el.setAttribute('class', cls);
  return el;
};
//=============================================================================
const makeCtx = (overrides: any = {}) => ({
  toLeadingMinusTex: () => ({ tex: '' }),
  scaleMathToFit: () => {},
  updateCommentLayout: () => {},
  resizeUserFuncFromLabel: () => {},
  ...overrides,
});
//=============================================================================
describe('applySubsystemBlockLabel', () => {
  test('From sets mathGroup transform attribute', () => {
    const group = makeGroup();
    const mathGroup = makeEl('g', 'label-math');
    group.appendChild(mathGroup);
    const block: any = {
      type: FieldNames.kFromType,
      group,
      width: 80,
      height: 40,
      params: { GotoTag: 'sig' },
    };

    applySubsystemBlockLabel(block, makeCtx());
    const transform = mathGroup.getAttribute('transform');
    expect(transform).toBeTruthy();
    expect(transform).toMatch(/translate/);
  });

  test('Goto shows circle and line when ShowNode is true', () => {
    const group = makeGroup();
    const mathGroup = makeEl('g', 'label-math');
    const circle = document.createElementNS(ns, 'circle');
    circle.setAttribute('class', 'label-node');
    const line = document.createElementNS(ns, 'line');
    line.setAttribute('class', 'label-node');
    group.appendChild(mathGroup);
    group.appendChild(circle);
    group.appendChild(line);
    const block: any = {
      type: FieldNames.kGotoType,
      group,
      width: 80,
      height: 40,
      params: { GotoTag: 'out', ShowNode: true },
    };

    applySubsystemBlockLabel(block, makeCtx());

    expect(circle.style.display).not.toBe('none');
    expect(line.style.display).not.toBe('none');
  });

  test('Goto hides circle and line when ShowNode is false', () => {
    const group = makeGroup();
    const mathGroup = makeEl('g', 'label-math');
    const circle = document.createElementNS(ns, 'circle');
    circle.setAttribute('class', 'label-node');
    const line = document.createElementNS(ns, 'line');
    line.setAttribute('class', 'label-node');
    group.appendChild(mathGroup);
    group.appendChild(circle);
    group.appendChild(line);
    const block: any = {
      type: FieldNames.kGotoType,
      group,
      width: 80,
      height: 40,
      params: { GotoTag: 'out', ShowNode: false },
    };

    applySubsystemBlockLabel(block, makeCtx());

    expect(circle.style.display).toBe('none');
    expect(line.style.display).toBe('none');
  });

  test('subsystem sets title text from params.name', () => {
    const group = makeGroup();
    const title = document.createElementNS(ns, 'text');
    title.setAttribute('class', 'block-text');
    const labelLayer = makeEl('g', 'subsystem-port-labels');
    group.appendChild(title);
    group.appendChild(labelLayer);
    const block: any = {
      type: FieldNames.kSubSystemType,
      group,
      width: 120,
      height: 80,
      params: { name: 'MySystem', subsystem: { blocks: [], connections: [] } },
      ports: [],
    };

    applySubsystemBlockLabel(block, makeCtx());

    expect(title.textContent).toBe('MySystem');
  });

  test('subsystem uses Subsystem as fallback title when name missing', () => {
    const group = makeGroup();
    const title = document.createElementNS(ns, 'text');
    title.setAttribute('class', 'block-text');
    const labelLayer = makeEl('g', 'subsystem-port-labels');
    group.appendChild(title);
    group.appendChild(labelLayer);
    const block: any = {
      type: FieldNames.kSubSystemType,
      group,
      width: 120,
      height: 80,
      params: { subsystem: { blocks: [], connections: [] } },
      ports: [],
    };

    applySubsystemBlockLabel(block, makeCtx());

    expect(title.textContent).toBe('Subsystem');
  });

  test('Inport / Outport show their Port number', () => {
    for (const type of [FieldNames.kInportType, FieldNames.kOutportType]) {
      const group = makeGroup();
      const mathGroup = makeEl('g', 'nf-port-formula');
      group.appendChild(mathGroup);
      const block: any = { type, group, width: 40, height: 24, params: { Port: 3 } };
      applySubsystemBlockLabel(block, makeCtx());
      const span = mathGroup.querySelector('.katex-target') as HTMLElement | null;
      expect(span?.dataset.tex ?? mathGroup.textContent).toBe('3');
    }
  });

  test('subsystem port labels are the names of the inner Inport / Outport blocks', () => {
    const group = makeGroup();
    const labelLayer = makeEl('g', 'subsystem-port-labels');
    group.appendChild(labelLayer);
    const block: any = {
      type: FieldNames.kSubSystemType,
      group,
      width: 120,
      height: 80,
      params: {
        name: 'S',
        subsystem: {
          blocks: [
            { id: 'u2', type: FieldNames.kInportType, params: { Port: 2, name: 'b' } },
            { id: 'u1', type: FieldNames.kInportType, params: { Port: 1 } },
            { id: 'y', type: FieldNames.kOutportType, params: { Port: 1, name: 'out' } },
          ],
          connections: [],
        },
      },
      ports: [
        { type: 'in', index: 0, y: 30 },
        { type: 'in', index: 1, y: 50 },
        { type: 'out', index: 0, y: 40 },
      ],
    };
    applySubsystemBlockLabel(block, makeCtx());
    const texts = Array.from(labelLayer.querySelectorAll('.subsystem-port-label')).map(
      (g) => (g.querySelector('.katex-target') as HTMLElement | null)?.dataset.tex ?? g.textContent
    );
    expect(texts).toHaveLength(3);
    expect(texts[0]).toContain('u1');
    expect(texts[1]).toContain('b');
    expect(texts[2]).toContain('out');
  });

  test('does nothing for non-matching block types', () => {
    const block: any = {
      type: FieldNames.kGain,
      group: makeGroup(),
      width: 60,
      height: 40,
      params: {},
    };
    expect(() => applySubsystemBlockLabel(block, makeCtx())).not.toThrow();
  });
});
//=============================================================================
