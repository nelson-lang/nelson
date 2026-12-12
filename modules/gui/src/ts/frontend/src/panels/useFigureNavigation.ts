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
import { rpc } from '../rpc/client';
import { createResponseOrder, withFigureSlot } from '../desktop/figureQueue';
import type { FigureAxesState, FigureTool } from '../rpc/figureTypes';
import type { FigureDisplayListResult } from '../rpc/types';
import { hitFigureAxes, pickRotatableAxes } from './figureAxes';
import { startModeGesture } from './figureModeGesture';
import { startFigurePanAt } from './figurePan';
import { rotateBoxSegments, type RotateBoxSegment } from './figureRotateBox';
import { startFigureZoomRegion } from './figureZoomRegion';
import { hitAxesRuler } from './figureRulerPan';
import { figureHistoryGroup } from './figureHistory';
import type { FigureLocalView } from './figureLocalView';
import type { FigureLocalHost } from './figureNavigationSession';
//=============================================================================
interface Options {
  handle: number;
  dl: FigureDisplayListResult | null;
  displayListParams: () => Record<string, unknown>;
  // `settled` marks the frame that ends a gesture: the page then drops its own view.
  apply: (frame: FigureDisplayListResult, settled: boolean) => void;
  // Draws the figure under this view at once, ahead of the engine; null drops it.
  viewLocally: (view: FigureLocalView | null) => void;
  axes: FigureAxesState | null;
  selectAxes: (handle: number) => void;
  action: (request: Record<string, unknown>) => Promise<unknown>;
  refreshProperties: () => Promise<void>;
  // Lets a pan draw each step at once from the last painted frame.
  localHost?: FigureLocalHost;
}
//=============================================================================
// Drag distance (px) that turns a modeless press into a pan/rotate instead of a
// data-tip pick.
const DRAG_THRESHOLD = 4;
type Rect = { left: number; top: number; width: number; height: number };
// The view of a turning axes.
export interface RotationReadout {
  azimuth: number;
  elevation: number;
}
export function useFigureNavigation(options: Options) {
  const { dl, handle, action, selectAxes } = options;
  const [tool, setToolState] = useState<FigureTool>('inspect');
  // the last engine mode taken up, and the tool picked here until the engine has it
  const modeRevision = useRef(-1);
  const pickedTool = useRef<FigureTool | null>(null);
  useEffect(() => {
    // A new figure starts modeless: a drag pans in 2D and rotates in 3D without
    // selecting a tool first.
    setToolState('inspect');
    modeRevision.current = -1;
    pickedTool.current = null;
  }, [handle]);
  // A mode set from the command line (zoom on, pan off...) selects its tool here.
  const interactionMode = dl?.interactionMode;
  useEffect(() => {
    if (!interactionMode || interactionMode.revision === modeRevision.current) return;
    modeRevision.current = interactionMode.revision;
    const next = figureToolOfMode(interactionMode.mode);
    if (pickedTool.current !== null) {
      if (pickedTool.current !== next) return;
      pickedTool.current = null;
    }
    setToolState(next);
  }, [interactionMode]);
  // A tool picked on the page becomes the mode of the figure.
  const setTool = (next: FigureTool) => {
    pickedTool.current = next;
    setToolState(next);
    // once the engine has it, its frames carry this tool or a later mode
    void action({ action: 'mode', mode: next }).finally(() => {
      if (pickedTool.current === next) pickedTool.current = null;
    });
  };
  const ordered = useRef(createResponseOrder()).current;
  const rotating = useRef(false);
  // Azimuth and elevation shown while an axes with RotateIndicator 'azimuthelevation' turns.
  const [rotationReadout, setRotationReadout] = useState<RotationReadout | null>(null);
  // RotateStyle 'box': the outline of the plot box turned by the drag, in figure pixels.
  const [rotationBox, setRotationBox] = useState<RotateBoxSegment[] | null>(null);
  const rotationWaiters = useRef<((active: boolean) => void)[]>([]);
  const generation = useRef(0);
  const queued = useRef<Record<string, unknown> | null>(null);
  const alive = useRef(true);
  const cancelDrag = useRef<(() => void) | null>(null);
  useEffect(() => {
    alive.current = true;
    rotating.current = false;
    queued.current = null;
    return () => {
      alive.current = false;
      generation.current++;
      queued.current = null;
      cancelDrag.current?.();
      rotationWaiters.current.splice(0).forEach((done) => done(false));
    };
  }, [handle]);

  const setView = (request: Record<string, unknown>) => {
    if (rotating.current) {
      queued.current = request;
      return;
    }
    if (!alive.current) return;
    const ticket = generation.current;
    rotating.current = true;
    void withFigureSlot(() =>
      ticket === generation.current && alive.current
        ? rpc<FigureDisplayListResult>('figure.setView', {
            ...options.displayListParams(),
            ...request,
          })
        : Promise.resolve(null)
    )
      .then(
        ordered((frame) => {
          if (frame && ticket === generation.current && alive.current) {
            options.apply(frame, !request.compactView);
            if (!request.compactView) void options.refreshProperties();
          }
        })
      )
      .catch(() => {
        if (!request.compactView && alive.current) options.viewLocally(null);
      })
      .finally(() => {
        if (ticket !== generation.current) return;
        rotating.current = false;
        const next = queued.current;
        queued.current = null;
        if (next && alive.current) setView(next);
        else rotationWaiters.current.splice(0).forEach((done) => done(alive.current));
      });
  };

  const rotationEnd = useRef<(() => void) | null>(null);
  const finishRotation = () => {
    // A command ends the held gesture; later pointer motion must not undo it.
    rotationEnd.current?.();
    return rotating.current
      ? new Promise<boolean>((resolve) => rotationWaiters.current.push(resolve))
      : Promise.resolve(alive.current);
  };

  // Rotate the subplot under the gesture origin. Absolute from the start point so
  // the drag cannot drift. Intermediate frames skip historyGroup to take the lean
  // C++ setView fast-path; the first and the final mouseup frame carry it so the
  // whole drag collapses to one undo step.
  const startRotateAt = (rect: Rect, originX: number, originY: number) => {
    if (!dl) return;
    cancelDrag.current?.();
    // A pan or zoom still held reaches the engine before the rotation.
    options.localHost?.session?.flush();
    const picked = pickRotatableAxes(dl.rotatableAxes, rect, originX, originY);
    // an axes kept out of the rotation mode (setAllowAxesRotate) is not turned
    if (picked?.modeAllowed === false) return;
    const view = picked?.view ?? dl.view;
    if (!view) return;
    const axesHandle = picked?.handle ?? options.axes?.handle ?? 0;
    if (axesHandle) selectAxes(axesHandle);
    let frame: number | null = null;
    const boxOnly = dl.interactionMode?.rotateStyle === 'box' && picked !== null;
    let azimuth = view[0],
      elevation = view[1],
      moved = false;
    const historyGroup = figureHistoryGroup();
    let historyOpened = false;
    const send = (compactView: boolean) => {
      const withHistory = !historyOpened || !compactView;
      historyOpened = true;
      setView({
        axesHandle,
        azimuth,
        elevation,
        compactView,
        ...(withHistory ? { historyGroup } : {}),
      });
    };
    const move = (next: MouseEvent) => {
      // as the reference: half a degree of azimuth and a degree of elevation per pixel
      azimuth = view[0] - (next.clientX - originX) * 0.5;
      elevation = Math.max(-90, Math.min(90, view[1] + (next.clientY - originY)));
      moved = true;
      if (picked?.rotateIndicator) setRotationReadout({ azimuth, elevation });
      if (boxOnly) {
        // only the outline turns; the scene waits for the release
        const [left, top, width, height] = picked!.rect;
        setRotationBox(
          rotateBoxSegments(picked!.boxAspect ?? [1, 1, 1], azimuth, elevation, [
            left * dl.width,
            top * dl.height,
            width * dl.width,
            height * dl.height,
          ])
        );
        return;
      }
      if (frame === null)
        frame = requestAnimationFrame(() => {
          frame = null;
          // The page turns the scene itself; the engine follows for ticks and labels.
          options.viewLocally({ axesHandle, azimuth, elevation });
          send(true);
        });
    };
    const cleanup = () => {
      window.removeEventListener('mousemove', move);
      window.removeEventListener('mouseup', up);
      window.removeEventListener('blur', up);
      if (frame !== null) cancelAnimationFrame(frame);
      cancelDrag.current = null;
      rotationEnd.current = null;
      if (alive.current) {
        setRotationReadout(null);
        setRotationBox(null);
      }
    };
    const up = () => {
      cleanup();
      if (moved && alive.current) {
        options.viewLocally({ axesHandle, azimuth, elevation });
        send(false);
      }
      endGesture();
    };
    // a press the ButtonDownFilter of the mode takes turns nothing
    const endGesture = startModeGesture(
      dl,
      'rotate',
      axesHandle,
      rect.width > 0 ? (originX - rect.left) / rect.width : 0,
      rect.height > 0 ? (originY - rect.top) / rect.height : 0,
      action,
      () => {
        cleanup();
        if (alive.current) options.viewLocally(null);
        endGesture();
      }
    );
    cancelDrag.current = up;
    rotationEnd.current = up;
    window.addEventListener('mousemove', move);
    window.addEventListener('mouseup', up);
    window.addEventListener('blur', up);
  };

  const startPanAt = (
    rect: Rect,
    originX: number,
    originY: number,
    ruler?: { axesHandle: number; dimension: 'x' | 'y' }
  ) => {
    if (!dl) return;
    startFigurePanAt(rect, originX, originY, {
      dl,
      axesHandle: ruler?.axesHandle ?? options.axes?.handle ?? 0,
      selectAxes,
      action,
      cancelDrag,
      host: options.localHost,
      ruler: ruler?.dimension,
    });
  };

  // Explicit-mode overlays (Rotate / Pan) start the gesture immediately.
  const startDrag = (event: ReactMouseEvent) => {
    if (!dl || event.button !== 0) return;
    event.preventDefault();
    startRotateAt(event.currentTarget.getBoundingClientRect(), event.clientX, event.clientY);
  };
  const startPan = (event: ReactMouseEvent) => {
    if (!dl || event.button !== 0) return;
    event.preventDefault();
    startPanAt(event.currentTarget.getBoundingClientRect(), event.clientX, event.clientY);
  };

  // Modeless default (Inspect tool): a click picks a data point, a drag beyond
  // the threshold pans (2D) or rotates (3D). The gesture starts from the press
  // origin so the first frame has the full delta.
  const beginModeless = (event: ReactMouseEvent, pick: (xFrac: number, yFrac: number) => void) => {
    if (!dl || event.button !== 0 || !dl.rotatableAxes?.length) return;
    const overlay = event.currentTarget;
    const rect = overlay.getBoundingClientRect();
    const originX = event.clientX,
      originY = event.clientY;
    // disableDefaultInteractivity turns off the modeless gesture (pan, rotate and data-tip pick)
    // for that axes; the explicit Pan/Rotate tools still work.
    const originAxis = hitFigureAxes(dl.rotatableAxes, rect, originX, originY);
    // a press on the x or y ruler of an axes drags that dimension alone
    const ruler = originAxis ? null : hitAxesRuler(dl.rotatableAxes, rect, originX, originY);
    if ((originAxis ?? ruler?.axis)?.interactive === false) return;
    let started = false;
    const onMove = (next: MouseEvent) => {
      if (
        started ||
        (Math.abs(next.clientX - originX) < DRAG_THRESHOLD &&
          Math.abs(next.clientY - originY) < DRAG_THRESHOLD)
      )
        return;
      started = true;
      detach();
      if (ruler) {
        startPanAt(rect, originX, originY, {
          axesHandle: ruler.axis.handle,
          dimension: ruler.dimension,
        });
        return;
      }
      // InteractionOptions may turn the drag gesture of this axes off
      // each axes of a figure mixing 2D and 3D ones keeps its own gesture, and
      // ax.Interactions may choose it
      const drag =
        originAxis?.drag ?? ((originAxis ? originAxis.is3d : dl.is3d) ? 'rotate' : 'pan');
      if (drag === 'rotate') {
        if (originAxis?.rotate !== false) startRotateAt(rect, originX, originY);
      } else if (drag === 'pan') {
        if (originAxis?.pan !== false) startPanAt(rect, originX, originY);
      } else if (drag === 'regionzoom' && originAxis) {
        startFigureZoomRegion(
          {
            button: 0,
            clientX: originX,
            clientY: originY,
            shiftKey: false,
            altKey: false,
            currentTarget: overlay,
            preventDefault: () => undefined,
          },
          { dl, axesHandle: originAxis.handle, selectAxes, action, cancelDrag, modeless: true }
        );
      }
    };
    const onUp = () => {
      detach();
      if (started || ruler || !alive.current || rect.width <= 0 || rect.height <= 0) return;
      if (originAxis?.datatips === false) return;
      pick((originX - rect.left) / rect.width, (originY - rect.top) / rect.height);
    };
    const detach = () => {
      window.removeEventListener('mousemove', onMove);
      window.removeEventListener('mouseup', onUp);
      if (cancelDrag.current === detach) cancelDrag.current = null;
    };
    // until it becomes a drag, the press is cancelled by dropping its listeners
    cancelDrag.current?.();
    cancelDrag.current = detach;
    window.addEventListener('mousemove', onMove);
    window.addEventListener('mouseup', onUp);
  };

  return {
    tool,
    setTool,
    startDrag,
    startPan,
    startRotateAt,
    startPanAt,
    beginModeless,
    cancelDrag,
    finishRotation,
    rotationReadout,
    rotationBox,
  };
}
//=============================================================================
// The tool of the page for an exploration mode of the figure: data cursor mode
// and no mode both inspect.
export function figureToolOfMode(mode: string): FigureTool {
  if (mode === 'plotedit') return 'edit';
  return mode === 'zoom' || mode === 'pan' || mode === 'rotate' || mode === 'brush'
    ? mode
    : 'inspect';
}
//=============================================================================
