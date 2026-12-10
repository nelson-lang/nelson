//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
// The insert gallery of the figure window: what the selected axes can take, and
// what it already shows.
//=============================================================================
export interface InsertState {
  kind: 'none' | 'cartesian' | 'polar';
  is3d: boolean;
  title: boolean;
  subtitle: boolean;
  xlabel: boolean;
  ylabel: boolean;
  zlabel: boolean;
  legend: boolean;
  colorbar: boolean;
  grid: boolean;
  xgrid: boolean;
  ygrid: boolean;
  zgrid: boolean;
  rgrid: boolean;
  thetagrid: boolean;
  light: boolean;
}
//=============================================================================
export type InsertItemKind = 'label' | 'toggle' | 'annotation' | 'light';
export interface InsertItem {
  id: string;
  kind: InsertItemKind;
  // the text of the button, translated by the caller
  label: string;
  // a label already there, or a toggle on
  on: boolean;
}
export interface InsertSection {
  id: string;
  label: string;
  items: InsertItem[];
}
//=============================================================================
export const ANNOTATIONS = [
  'textarrow',
  'arrow',
  'doublearrow',
  'line',
  'textbox',
  'rectangle',
  'ellipse',
] as const;
export type AnnotationItem = (typeof ANNOTATIONS)[number];
//=============================================================================
// Annotations go on any figure; the rest needs a selected axes, and only what
// suits it: no x, y or z label on polar axes, z only in 3D, a light only on
// 3D cartesian axes.
export function insertGallerySections(state: InsertState | null): InsertSection[] {
  const kind = state?.kind ?? 'none';
  const on = (id: keyof InsertState) => !!state?.[id];
  const item = (id: keyof InsertState, itemKind: InsertItemKind, label: string): InsertItem => ({
    id,
    kind: itemKind,
    label,
    on: on(id),
  });
  const sections: InsertSection[] = [];
  if (kind !== 'none') {
    const labels = [item('title', 'label', 'Title'), item('subtitle', 'label', 'Subtitle')];
    if (kind === 'cartesian') {
      labels.push(item('xlabel', 'label', 'X label'), item('ylabel', 'label', 'Y label'));
      if (state?.is3d) labels.push(item('zlabel', 'label', 'Z label'));
    }
    sections.push({ id: 'labels', label: 'Titles and labels', items: labels });
    sections.push({
      id: 'legends',
      label: 'Legend and colorbar',
      items: [item('legend', 'toggle', 'Legend'), item('colorbar', 'toggle', 'Colorbar')],
    });
    const grids =
      kind === 'polar'
        ? [item('rgrid', 'toggle', 'R grid'), item('thetagrid', 'toggle', 'Theta grid')]
        : [
            item('xgrid', 'toggle', 'X grid'),
            item('ygrid', 'toggle', 'Y grid'),
            ...(state?.is3d ? [item('zgrid', 'toggle', 'Z grid')] : []),
          ];
    sections.push({
      id: 'grids',
      label: 'Grids',
      items: [item('grid', 'toggle', 'All grids'), ...grids],
    });
  }
  sections.push({
    id: 'annotations',
    label: 'Annotations',
    items: ANNOTATIONS.map((id) => ({
      id,
      kind: 'annotation' as const,
      label: ANNOTATION_LABELS[id],
      on: false,
    })),
  });
  if (kind === 'cartesian' && state?.is3d)
    sections.push({
      id: 'lighting',
      label: 'Lighting',
      items: [{ id: 'light', kind: 'light', label: 'Light source', on: on('light') }],
    });
  return sections;
}
//=============================================================================
export const ANNOTATION_LABELS: Record<AnnotationItem, string> = {
  textarrow: 'Text arrow',
  arrow: 'Arrow',
  doublearrow: 'Double arrow',
  line: 'Line',
  textbox: 'Text box',
  rectangle: 'Rectangle',
  ellipse: 'Ellipse',
};
//=============================================================================
// The dragged points of an annotation in figure fractions from the bottom left
// corner, as the engine takes them, from client points over the figure stage.
export function annotationPoints(
  stage: { left: number; top: number; width: number; height: number },
  start: { x: number; y: number },
  end: { x: number; y: number }
): { x: [number, number]; y: [number, number] } {
  const fx = (value: number) => clamp01((value - stage.left) / Math.max(1, stage.width));
  const fy = (value: number) => clamp01(1 - (value - stage.top) / Math.max(1, stage.height));
  return { x: [fx(start.x), fx(end.x)], y: [fy(start.y), fy(end.y)] };
}
function clamp01(value: number): number {
  return Math.min(1, Math.max(0, value));
}
//=============================================================================
// The keys of the in-place text editor: Enter keeps the text, Shift+Enter breaks
// the line, Escape gives up the change.
export function textEditorKey(key: string, shift: boolean): 'commit' | 'cancel' | null {
  if (key === 'Escape') return 'cancel';
  if (key === 'Enter' && !shift) return 'commit';
  return null;
}
//=============================================================================
