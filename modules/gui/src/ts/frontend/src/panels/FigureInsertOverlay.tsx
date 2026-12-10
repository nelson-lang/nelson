//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useEffect, useRef, useState } from 'react';
import type { MouseEvent as ReactMouseEvent } from 'react';
import { t, tf } from '../i18n';
import { ANNOTATION_LABELS, annotationPoints, textEditorKey } from './insertGalleryModel';
import type { AnnotationItem } from './insertGalleryModel';
//=============================================================================
// The text an insertion opens: box in figure fractions from the bottom left
// corner, font size in points.
export interface FigureTextEdit {
  handle: number;
  text: string;
  box: [number, number, number, number];
  fontSize: number;
  group: string;
}
//=============================================================================
interface PlacerProps {
  item: AnnotationItem;
  place: (points: { x: [number, number]; y: [number, number] }) => void;
  cancel: () => void;
}
//=============================================================================
// Drawing an annotation: press, drag and release over the figure; a click gives
// the default size. Escape gives up.
export function FigureAnnotationPlacer(props: PlacerProps): JSX.Element {
  const { cancel } = props;
  const [drag, setDrag] = useState<{ x0: number; y0: number; x1: number; y1: number } | null>(null);
  useEffect(() => {
    const escape = (event: KeyboardEvent) => {
      if (event.key === 'Escape') cancel();
    };
    window.addEventListener('keydown', escape);
    return () => window.removeEventListener('keydown', escape);
  }, [cancel]);
  const local = (event: ReactMouseEvent) => {
    const rect = event.currentTarget.getBoundingClientRect();
    return { x: event.clientX - rect.left, y: event.clientY - rect.top };
  };
  const label = t(ANNOTATION_LABELS[props.item]);
  return (
    <div
      className="figure-annotation-placer"
      role="application"
      aria-label={tf('Drag on the figure to draw: %1', label)}
      onMouseDown={(event) => {
        event.stopPropagation();
        if (event.button !== 0) return;
        const point = local(event);
        setDrag({ x0: point.x, y0: point.y, x1: point.x, y1: point.y });
      }}
      onMouseMove={(event) => {
        if (!drag) return;
        const point = local(event);
        setDrag({ ...drag, x1: point.x, y1: point.y });
      }}
      onMouseUp={(event) => {
        if (!drag) return;
        const rect = event.currentTarget.getBoundingClientRect();
        const point = local(event);
        setDrag(null);
        props.place(
          annotationPoints(
            { left: 0, top: 0, width: rect.width, height: rect.height },
            { x: drag.x0, y: drag.y0 },
            point
          )
        );
      }}
      onContextMenu={(event) => {
        event.preventDefault();
        cancel();
      }}
    >
      <div className="figure-annotation-hint">
        {tf('Drag on the figure to draw: %1', label)}
        <span className="figure-workspace-muted"> · {t('Esc to cancel')}</span>
      </div>
      {drag && <PlacerPreview item={props.item} {...drag} />}
    </div>
  );
}
//=============================================================================
function PlacerPreview(props: {
  item: AnnotationItem;
  x0: number;
  y0: number;
  x1: number;
  y1: number;
}): JSX.Element {
  const { item, x0, y0, x1, y1 } = props;
  const left = Math.min(x0, x1);
  const top = Math.min(y0, y1);
  const width = Math.abs(x1 - x0);
  const height = Math.abs(y1 - y0);
  let shape: JSX.Element;
  if (item === 'rectangle' || item === 'textbox')
    shape = <rect x={left} y={top} width={width} height={height} />;
  else if (item === 'ellipse')
    shape = <ellipse cx={left + width / 2} cy={top + height / 2} rx={width / 2} ry={height / 2} />;
  else
    shape = (
      <line
        x1={x0}
        y1={y0}
        x2={x1}
        y2={y1}
        markerEnd={item === 'line' ? undefined : 'url(#figure-annotation-head)'}
        markerStart={item === 'doublearrow' ? 'url(#figure-annotation-head)' : undefined}
      />
    );
  return (
    <svg className="figure-annotation-preview" aria-hidden="true">
      <defs>
        <marker
          id="figure-annotation-head"
          viewBox="0 0 10 10"
          refX="9"
          refY="5"
          markerWidth="8"
          markerHeight="8"
          orient="auto-start-reverse"
        >
          <path d="M0 0 10 5 0 10z" />
        </marker>
      </defs>
      {shape}
    </svg>
  );
}
//=============================================================================
interface EditorProps {
  edit: FigureTextEdit;
  commit: (text: string) => void;
  cancel: () => void;
}
//=============================================================================
// Typing a label or the text of an annotation in place, over the text itself.
export function FigureTextEditor(props: EditorProps): JSX.Element {
  const { edit } = props;
  const [text, setText] = useState(edit.text);
  const done = useRef(false);
  const area = useRef<HTMLTextAreaElement>(null);
  useEffect(() => {
    area.current?.focus();
    area.current?.select();
  }, []);
  const finish = (keep: boolean) => {
    if (done.current) return;
    done.current = true;
    if (keep && text !== edit.text) props.commit(text);
    else props.cancel();
  };
  const lines = Math.max(1, text.split('\n').length);
  return (
    <textarea
      ref={area}
      className="figure-text-editor"
      aria-label={t('Edit text')}
      value={text}
      rows={lines}
      spellCheck={false}
      style={{
        left: `${edit.box[0] * 100}%`,
        bottom: `${edit.box[1] * 100}%`,
        minWidth: `max(${edit.box[2] * 100}%, 90px)`,
        fontSize: `${(edit.fontSize * 4) / 3}px`,
      }}
      onChange={(event) => setText(event.target.value)}
      onKeyDown={(event) => {
        event.stopPropagation();
        const action = textEditorKey(event.key, event.shiftKey);
        if (!action) return;
        event.preventDefault();
        finish(action === 'commit');
      }}
      onMouseDown={(event) => event.stopPropagation()}
      onBlur={() => finish(true)}
    />
  );
}
//=============================================================================
