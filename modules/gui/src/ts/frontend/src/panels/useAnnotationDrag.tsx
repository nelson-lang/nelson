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
import type { KeyboardEvent as ReactKeyboardEvent, MouseEvent as ReactMouseEvent } from 'react';
import {
  annotationAt,
  annotationHandles,
  draggedPosition,
  gripCursor,
} from './annotationDragModel';
import type { AnnotationHit, FigureAnnotationShape } from './annotationDragModel';
//=============================================================================
interface Options {
  shapes?: FigureAnnotationShape[];
  // annotations take the pointer only in the default inspection
  enabled: boolean;
  place: (handle: number, position: [number, number, number, number]) => void;
  // select one annotation, or none with 0
  select: (handle: number) => void;
  // delete the selected annotations
  remove: (handles: number[]) => void;
}
interface Drag {
  hit: AnnotationHit;
  x: number;
  y: number;
  width: number;
  height: number;
}
// A press that moves less than this is a click, which leaves the shape in place.
const CLICK_PIXELS = 2;
//=============================================================================
// A press on an annotation selects it and drags it, or one of its grips, instead
// of the view; the outline follows the pointer and the release places the
// annotation. A press elsewhere clears the selection; Delete removes it.
export function useAnnotationDrag(options: Options) {
  const [drag, setDrag] = useState<Drag | null>(null);
  const [position, setPosition] = useState<[number, number, number, number] | null>(null);
  const [cursor, setCursor] = useState<string | undefined>(undefined);
  const latest = useRef(options);
  latest.current = options;
  const hitAt = (event: ReactMouseEvent) => {
    const rect = event.currentTarget.getBoundingClientRect();
    return {
      rect,
      hit: annotationAt(
        latest.current.shapes,
        rect.width,
        rect.height,
        event.clientX - rect.left,
        event.clientY - rect.top
      ),
    };
  };
  useEffect(() => {
    if (!drag) return;
    let moved = false;
    let next = drag.hit.shape.position;
    const follow = (event: MouseEvent) => {
      const dx = event.clientX - drag.x;
      const dy = event.clientY - drag.y;
      moved = moved || Math.hypot(dx, dy) > CLICK_PIXELS;
      if (!moved) return;
      next = draggedPosition(
        drag.hit.shape.position,
        drag.hit.grip,
        dx / drag.width,
        -dy / drag.height
      );
      setPosition(next);
    };
    const release = () => {
      setDrag(null);
      setPosition(null);
      if (moved) latest.current.place(drag.hit.shape.handle, next);
    };
    window.addEventListener('mousemove', follow);
    window.addEventListener('mouseup', release);
    return () => {
      window.removeEventListener('mousemove', follow);
      window.removeEventListener('mouseup', release);
    };
  }, [drag]);
  return {
    // true when the press took an annotation
    down: (event: ReactMouseEvent): boolean => {
      if (!latest.current.enabled || event.button !== 0) return false;
      const { rect, hit } = hitAt(event);
      const selected = selectedHandles(latest.current.shapes);
      if (!hit) {
        if (selected.length) latest.current.select(0);
        return false;
      }
      if (!hit.shape.selected || selected.length > 1) latest.current.select(hit.shape.handle);
      event.preventDefault();
      event.stopPropagation();
      setDrag({ hit, x: event.clientX, y: event.clientY, width: rect.width, height: rect.height });
      return true;
    },
    hover: (event: ReactMouseEvent) => {
      const hit = latest.current.enabled && event.buttons === 0 ? hitAt(event).hit : null;
      const next = hit ? gripCursor(hit.grip) : undefined;
      if (next !== cursor) setCursor(next);
    },
    // true when the key removed the selection
    key: (event: ReactKeyboardEvent): boolean => {
      if (!latest.current.enabled || drag || (event.key !== 'Delete' && event.key !== 'Backspace'))
        return false;
      const selected = selectedHandles(latest.current.shapes);
      if (!selected.length) return false;
      event.preventDefault();
      latest.current.remove(selected);
      return true;
    },
    // ends the drag in progress, leaving the annotation where it was
    cancel: () => {
      setDrag(null);
      setPosition(null);
    },
    cursor: drag ? gripCursor(drag.hit.grip) : cursor,
    preview: (
      <>
        {drag && position && (
          <AnnotationDragPreview kind={drag.hit.shape.kind} position={position} />
        )}
        <AnnotationHandles
          shapes={options.shapes}
          moving={drag && position ? { handle: drag.hit.shape.handle, position } : null}
        />
      </>
    ),
  };
}
//=============================================================================
function selectedHandles(shapes: FigureAnnotationShape[] | undefined): number[] {
  return (shapes ?? []).filter((shape) => shape.selected).map((shape) => shape.handle);
}
//=============================================================================
// The handles of the selected annotations; those of a dragged one follow it.
function AnnotationHandles(props: {
  shapes?: FigureAnnotationShape[];
  moving: { handle: number; position: [number, number, number, number] } | null;
}): JSX.Element | null {
  const selected = (props.shapes ?? []).filter((shape) => shape.selected);
  if (!selected.length) return null;
  return (
    <div className="figure-annotation-handles" aria-hidden="true">
      {selected.flatMap((shape) => {
        const position =
          props.moving?.handle === shape.handle ? props.moving.position : shape.position;
        return annotationHandles({ kind: shape.kind, position }).map(([grip, x, y]) => (
          <span
            key={`${shape.handle}-${grip}`}
            data-grip={grip}
            style={{ left: `${x * 100}%`, top: `${(1 - y) * 100}%` }}
          />
        ));
      })}
    </div>
  );
}
//=============================================================================
function AnnotationDragPreview(props: {
  kind: FigureAnnotationShape['kind'];
  position: [number, number, number, number];
}): JSX.Element {
  const [x, y, w, h] = props.position;
  return (
    <svg
      className="figure-annotation-preview"
      viewBox="0 0 1 1"
      preserveAspectRatio="none"
      aria-hidden="true"
    >
      {props.kind === 'line' ? (
        <line x1={x} y1={1 - y} x2={x + w} y2={1 - (y + h)} vectorEffect="non-scaling-stroke" />
      ) : (
        <rect x={x} y={1 - (y + h)} width={w} height={h} vectorEffect="non-scaling-stroke" />
      )}
    </svg>
  );
}
//=============================================================================
