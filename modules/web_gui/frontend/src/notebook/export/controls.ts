//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
/* eslint-disable @typescript-eslint/no-explicit-any -- Serialized notebook control props are intentionally heterogeneous. */
// Static view of an interactive control, shared by the HTML, Word and Markdown exports.
import { escHtml } from './inline';
//=============================================================================
export type ControlKind =
  | 'range'
  | 'range2'
  | 'number'
  | 'choice'
  | 'check'
  | 'toggle'
  | 'text'
  | 'color'
  | 'date'
  | 'file'
  | 'variable'
  | 'button';
export interface ControlView {
  kind: ControlKind;
  label: string;
  varName: string;
  /** The current value as the control shows it. */
  value: string;
  min?: string;
  max?: string;
  /** Thumb positions in [0, 1]: one for a slider, two for a range slider. */
  thumbs?: number[];
  on?: boolean;
  color?: string;
  /** Caption of the file browser button. */
  action?: string;
}
//=============================================================================
export const CONTROL_KINDS: Record<string, ControlKind> = {
  slider: 'range',
  rangeslider: 'range2',
  numberfield: 'number',
  dropdown: 'choice',
  checkbox: 'check',
  statebutton: 'toggle',
  textfield: 'text',
  colorpicker: 'color',
  datepicker: 'date',
  filebrowser: 'file',
  varselect: 'variable',
  runbutton: 'button',
};
//=============================================================================
/** The static view of a control block, or null for any other block; `t` translates the UI words. */
export function controlView(
  block: any,
  t: (key: string) => string = (key) => key
): ControlView | null {
  const kind = CONTROL_KINDS[block?.type];
  if (!kind) return null;
  const p = block.props ?? {};
  const varName = String(p.varName ?? '');
  const label = String(p.label || varName);
  const view: ControlView = { kind, label, varName, value: '' };
  switch (kind) {
    case 'range': {
      const [min, max] = [Number(p.min), Number(p.max)];
      view.value = formatNum(Number(p.value));
      view.min = formatNum(min);
      view.max = formatNum(max);
      view.thumbs = [fraction(Number(p.value), min, max)];
      break;
    }
    case 'range2': {
      const [min, max] = [Number(p.min), Number(p.max)];
      const [low, high] = [Number(p.low), Number(p.high)];
      view.value = `[${formatNum(low)}, ${formatNum(high)}]`;
      view.min = formatNum(min);
      view.max = formatNum(max);
      view.thumbs = [fraction(low, min, max), fraction(high, min, max)];
      break;
    }
    case 'choice': {
      const values = splitList(p.options);
      const labels = splitList(p.labels);
      const index = values.indexOf(String(p.value ?? ''));
      view.value = (index >= 0 ? labels[index] : undefined) ?? String(p.value ?? '');
      break;
    }
    case 'check':
      view.on = !!p.checked;
      view.value = view.on ? 'true' : 'false';
      break;
    case 'toggle':
      view.on = !!p.on;
      view.value = view.on ? 'true' : 'false';
      break;
    case 'color':
      view.value = String(p.value ?? '');
      view.color = /^#[0-9a-f]{6}$/i.test(view.value) ? view.value : '#000000';
      break;
    case 'file':
      view.value = String(p.filename || '') || t('no file');
      view.action = t('Browse…');
      break;
    case 'variable':
      view.value = String(p.value || '') || t('(none)');
      break;
    case 'button':
      view.label = String(p.caption || '') || t('Run');
      view.value = view.label;
      break;
    default:
      view.value = String(p.value ?? '');
  }
  return view;
}
//=============================================================================
/** The control drawn with the notebook's own markup and classes, frozen at its value. */
export function controlToHtml(v: ControlView): string {
  const head = `<span class="nls-control-label">${escHtml(v.label)}</span>${badge(v)}`;
  switch (v.kind) {
    case 'range':
    case 'range2':
      return (
        `<div class="nls-slider"><div class="nls-slider-head">${head}` +
        `<span class="nls-slider-value">${escHtml(v.value)}</span></div>` +
        track(v.thumbs ?? []) +
        `<div class="nls-slider-scale"><span>${escHtml(v.min ?? '')}</span>` +
        `<span>${escHtml(v.max ?? '')}</span></div></div>`
      );
    case 'check':
      return (
        `<div class="nls-control"><span class="x-check${v.on ? ' is-on' : ''}">` +
        `${v.on ? '&#10003;' : ''}</span>${head}</div>`
      );
    case 'toggle':
      return `<div class="nls-control nls-control-button"><span class="nls-btn nls-statebtn${
        v.on ? ' is-on' : ''
      }">${v.on ? '&#9679;' : '&#9675;'} ${escHtml(v.label)}</span>${badge(v)}</div>`;
    case 'color':
      return (
        `<div class="nls-control">${head}<span class="nls-color-value">${escHtml(v.value)}</span>` +
        `<span class="x-swatch" style="background:${v.color}"></span></div>`
      );
    case 'file':
      return `<div class="nls-control">${head}<span class="nls-btn x-field">${escHtml(
        v.action ?? ''
      )}</span><span class="nls-file-name">${escHtml(v.value)}</span></div>`;
    case 'button':
      return (
        `<div class="nls-control nls-control-button">` +
        `<span class="nls-btn nls-btn-primary">${escHtml(v.label)}</span></div>`
      );
    default: {
      const caret =
        v.kind === 'choice' || v.kind === 'variable' ? '<span class="x-caret">&#9662;</span>' : '';
      return `<div class="nls-control">${head}<span class="x-field">${escHtml(
        v.value
      )}${caret}</span></div>`;
    }
  }
}
//=============================================================================
export interface TextPart {
  text: string;
  role?: 'label' | 'badge' | 'value' | 'swatch' | 'dim';
}
/** The control as a line of text parts, for formats that cannot hold HTML. */
export function controlToText(v: ControlView): TextPart[] {
  const named = (): TextPart[] => [
    { text: v.label, role: 'label' },
    { text: ' ' },
    { text: v.varName, role: 'badge' },
  ];
  switch (v.kind) {
    case 'range':
    case 'range2':
      return [
        ...named(),
        { text: `  ${v.min} `, role: 'dim' },
        { text: textTrack(v.thumbs ?? []) },
        { text: ` ${v.max}  `, role: 'dim' },
        { text: `= ${v.value}`, role: 'value' },
      ];
    case 'check':
      return [{ text: v.on ? '☑ ' : '☐ ' }, ...named()];
    case 'toggle':
      return [
        { text: v.on ? '● ' : '○ ' },
        ...named(),
        { text: v.on ? '  (on)' : '  (off)', role: 'dim' },
      ];
    case 'color':
      return [
        ...named(),
        { text: '  ' },
        { text: '■', role: 'swatch' },
        { text: ` ${v.value}`, role: 'value' },
      ];
    case 'button':
      return [{ text: `[ ${v.label} ]`, role: 'label' }];
    default: {
      const caret = v.kind === 'choice' || v.kind === 'variable' ? ' ▾' : '';
      return [...named(), { text: '  ' }, { text: `${v.value}${caret}`, role: 'value' }];
    }
  }
}
//=============================================================================
function badge(v: ControlView): string {
  return v.varName ? `<span class="nls-var-badge">${escHtml(v.varName)}</span>` : '';
}
//=============================================================================
function track(thumbs: number[]): string {
  const pct = (x: number) => `${(x * 100).toFixed(1)}%`;
  const left = thumbs.length > 1 ? thumbs[0] : 0;
  const right = thumbs.length > 1 ? thumbs[1] : (thumbs[0] ?? 0);
  return (
    `<div class="x-track"><div class="x-fill" style="left:${pct(left)};width:${pct(
      right - left
    )}"></div>` +
    thumbs.map((x) => `<div class="x-thumb" style="left:${pct(x)}"></div>`).join('') +
    '</div>'
  );
}
//=============================================================================
const TRACK_CELLS = 16;
function textTrack(thumbs: number[]): string {
  const cells = Array.from({ length: TRACK_CELLS }, () => '─');
  const at = thumbs.map((x) => Math.round(x * (TRACK_CELLS - 1)));
  const from = at.length > 1 ? at[0] : 0;
  const to = at.length > 1 ? at[1] : (at[0] ?? 0);
  for (let i = from; i <= to; i++) cells[i] = '━';
  for (const i of at) cells[i] = '●';
  return cells.join('');
}
//=============================================================================
function fraction(v: number, min: number, max: number): number {
  if (!Number.isFinite(v) || !Number.isFinite(min) || !Number.isFinite(max) || max <= min) return 0;
  return Math.min(1, Math.max(0, (v - min) / (max - min)));
}
//=============================================================================
function formatNum(n: number): string {
  if (!Number.isFinite(n)) return String(n);
  return Number.isInteger(n) ? String(n) : n.toFixed(2);
}
//=============================================================================
function splitList(s: unknown): string[] {
  return String(s ?? '')
    .split(',')
    .map((x) => x.trim())
    .filter(Boolean);
}
//=============================================================================
