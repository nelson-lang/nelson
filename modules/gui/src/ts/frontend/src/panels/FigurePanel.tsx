//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { openFigurePrintPreview } from './figurePrint';
import { useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState } from 'react';
import { hydrateFigureImages, onPush, rpc } from '../rpc/client';
import { webPrompt } from '../components/PromptHost';
import type { FigureDisplayListResult, UIControl } from '../rpc/types';
import { FigureCanvas } from './FigureCanvas';
import { useFigureInspector } from './useFigureInspector';
import { useInspectorModel } from './useInspectorModel';
import { useFigureNavigation } from './useFigureNavigation';
import { startFigureZoomRegion } from './figureZoomRegion';
import {
  brushMenuItems,
  brushMenuRequest,
  copyBrushedText,
  startFigureBrushRegion,
} from './figureBrushRegion';
import {
  figurePixelOf,
  frameGripCursor,
  frameHitAt,
  frameHoldsObjects,
  editKeyRequest,
  startFigureEditSelect,
  editOpenRequest,
  startFigureFrameDrag,
} from './figureEditSelect';
import {
  dataTipAt,
  dataTipBoxAt,
  startDataTipLabelDrag,
  dataTipMenuItems,
  dataTipMenuRequest,
  dataTipMenuTargetAt,
  startDataTipDrag,
} from './figureDataTipDrag';
import { useFigureQuickActions } from './useFigureQuickActions';
import { FigureAxesToolbar } from './FigureAxesToolbar';
import { FigureAnnotationPlacer, FigureTextEditor } from './FigureInsertOverlay';
import { useAnnotationDrag } from './useAnnotationDrag';
import { claimGesture } from './figureInteractionController';
import { CONTROL_BUTTON_DOWN_ACTION, controlForButtonDown } from './figureControlPress';
import { useFigureInteractionController } from './useFigureInteractionController';
import type { FigureTextEdit } from './FigureInsertOverlay';
import type { AnnotationItem, InsertState } from './insertGalleryModel';
import { canvasContextMenu, hitFigureAxes, pickRotatableAxes } from './figureAxes';
import { objectMenuRequest, objectMenuTarget, type ObjectMenuTarget } from './figureObjectMenu';
import { isEngineBusy } from '../desktop/engineSession';
import { useFigureEditMenu } from './useFigureEditMenu';
import {
  menuNodes,
  modeMenuItems,
  modeMenuRequest,
  MODE_MENU_ZOOM_OUT,
  type FigureMode,
  type ModeMenuAnswer,
} from './figureModeMenu';
import type { FigureActionResult } from '../rpc/figureTypes';
import { useFigureWheelZoom } from './useFigureWheelZoom';
import { useFigurePinch } from './useFigurePinch';
import { FigureToolbar } from './FigureToolbar';
import { isFigureDrawingTarget, isFigureFormTarget } from './figureShortcuts';
import { FigureInspector } from './FigureInspector';
import { axesOfTreeNode } from './figureTree';
import { FigureInspection } from './FigureInspection';
import { FigureLegend } from './FigureLegend';
import { useFigurePreferences } from './figurePreferences';
import {
  FIGURE_EXPORT_FORMATS,
  fetchFigureExport,
  figureSaveAsLabel,
  figureSavePath,
  useFigureExport,
} from './useFigureExport';
import { chooseSavePath } from '../components/DesktopFilePickerHost';
import { isWasmRuntime } from '../desktop/platform';
import './figureWorkspace.css';
import { FigureControls } from './FigureControls';
import {
  installUiHtmlMessageBridge,
  releaseUiHtmlHosts,
  retainUiHtmlHosts,
  syncUiHtmlHosts,
} from './uihtmlHost';
import type { UiHtmlBridge } from './uihtmlHost';
import { FigureMenuBar, ContextMenuPopup } from './FigureMenuBar';
import {
  figureDefaultMenus,
  figureMenuBarMenus,
  liveMenuActions,
  type DefaultMenuActions,
} from './figureDefaultMenus';
import { figureUsesNativeMenu, useFigureNativeMenu } from './figureNativeMenu';
import { useFigureMenuAccelerators } from './useFigureMenuAccelerators';
import { figurePointerCursor, ROTATE_CURSOR } from './figurePointer';
import { FIGURE_OVERLAY_CLASS } from './figureOverlay';
import { noteFigureFramePresented } from './figureInputLatency';
import { FigureToolbars } from './FigureToolbars';
import { figureWindowNeedsResize, positionFigureControl } from './figureControlLayout';
import {
  canvasPlaceOf,
  canvasShift,
  createDrawingAreaReporter,
  drawingAreaOrigin,
  windowKeptSize,
  type CanvasPlace,
} from './figureWindowPlace';
import type { MenuNode } from '../rpc/types';
import { createResponseOrder, fetchDisplayList, withFigureSlot } from '../desktop/figureQueue';
import {
  createHoverTipTracker,
  hoverTipFromResult,
  HoverTipOverlay,
  type HoverTip,
} from './figureHoverTip';
import { startDetachedHeartbeat } from '../desktop/figureDetach';
import { undockFigure } from '../desktop/desktop';
import {
  hasCompleteFigureWebGlGeometry,
  isMatrixOnlyWebGlFrame,
  queueFigureWebGlAnimationFrameForHandle,
  retainFigureDisplayListWebGlGeometry,
} from './figureWebGlGeometry';
import { hasCompleteFigureSurfaceGrids } from './figureSurfaceGrids';
import { viewFigureLocally, type FigureLocalView } from './figureLocalView';
import type { FigureLocalHost } from './figureNavigationSession';
import type { FigureWebGlGeometry } from './figureWebGlGeometry';
import { useFigureMouse } from './useFigureMouse';
import { createLatestAnimationFrameQueue } from './figureAnimationFrameQueue';
import { hasFigureLayout, reuseStableDisplayListParts } from './figureDisplayListReuse';
import { loadInitialFigureSnapshot } from './figureInitialSnapshot';
import { t, tf } from '../i18n';
//=============================================================================
type PanelApi = {
  maximize: () => void;
  isMaximized: () => boolean;
  exitMaximized: () => void;
};
//=============================================================================
function hasNonEmptyStableParts(displayList: FigureDisplayListResult | null): boolean {
  if (!displayList) return false;
  return (
    (displayList.controls?.length ?? 0) > 0 ||
    (displayList.menus?.length ?? 0) > 0 ||
    (displayList.toolbars?.length ?? 0) > 0 ||
    (displayList.contextMenu?.length ?? 0) > 0 ||
    displayList.contextMenuHandle !== undefined ||
    (displayList.axesContextMenus?.length ?? 0) > 0
  );
}
//=============================================================================
// Runs the callback once the current layout has been painted. The timer covers
// a window whose animation frames are throttled.
function runOncePainted(callback: { current: (() => void) | null }): void {
  let done = false;
  const run = () => {
    if (done) return;
    done = true;
    callback.current?.();
  };
  window.requestAnimationFrame(() => window.requestAnimationFrame(run));
  window.setTimeout(run, 150);
}
//=============================================================================
// Picks the axes under the pointer so a drag rotates only that one. `rect`
// values are normalized top-origin figure fractions, so the pointer is mapped to
// the same space through the overlay's bounding box. Over a margin it falls back
// to the first axes. Returns null only for an engine that sends no per-axes
// information.
export { pickRotatableAxes } from './figureAxes';
//=============================================================================
// The backend serializes the figure as a draw list (RenderWeb) with Nelson's own
// projection, replayed on a canvas for 2D and 3D. Rotation is
// server-authoritative: a drag sends the new View to the engine, which returns
// the fresh draw list in one round-trip.
export function FigurePanel({
  handle,
  title,
  panelApi,
  standalone,
  inline,
  reloadToken,
  onPopOut,
  engineIdleAtOpen,
}: {
  handle: number;
  title: string;
  panelApi?: PanelApi;
  standalone?: boolean;
  // The interpreter was at its prompt when the panel opened: no animation is
  // running, so the first frame is fetched without delay.
  engineIdleAtOpen?: boolean;
  // Embedded in a document (Notebook): do not steal keyboard focus on mount,
  // which would pull the caret out of the surrounding editor.
  inline?: boolean;
  // Inline only: changes when a re-run redraws the figure behind this reused
  // handle. The panel then refetches the display list, keeping the current frame
  // until the new one loads.
  reloadToken?: string | number;
  // Inline only: "open in figure window", hands the figure to the desktop.
  onPopOut?: () => void;
}): JSX.Element {
  const [dl, setDl] = useState<FigureDisplayListResult | null>(null);
  const displayListRef = useRef<FigureDisplayListResult | null>(null);
  // Last frame the engine painted; displayListRef may show it under a view held by the page.
  const paintedDisplayListRef = useRef<FigureDisplayListResult | null>(null);
  const localViewRef = useRef<FigureLocalView | null>(null);
  const acceptDisplayListRef = useRef<((next: FigureDisplayListResult) => void) | null>(null);
  const ordered = useRef(createResponseOrder()).current;
  // Counts pushed frames: a fetched display list older than the latest pushed
  // frame must not overwrite it (an animation may push no frame afterwards).
  const pushedFrameSeqRef = useRef(0);
  const animationFrameQueueRef = useRef(
    createLatestAnimationFrameQueue<FigureDisplayListResult>((next) =>
      acceptDisplayListRef.current?.(next)
    )
  );
  const retainedWebGlGeometryRef = useRef(new Map<number, FigureWebGlGeometry>());
  const initialDisplayListLoadedRef = useRef(false);
  const liveAnimationFrameSeenRef = useRef(false);
  // Title honors NumberTitle / Name; the backend pushes updates via figure.title.
  const [liveTitle, setLiveTitle] = useState(title);
  useEffect(() => setLiveTitle(title), [title]);
  useEffect(() => {
    return onPush('figure.title', (p) => {
      const d = p as { handle: number; title: string };
      if (d.handle === handle) setLiveTitle(d.title);
    });
  }, [handle]);
  const [maximized, setMaximized] = useState(false);
  const { preferences, change: changePreference } = useFigurePreferences();
  const { properties: inspectorOpen, details: detailsVisible } = preferences;
  // ToolBar 'none' hides the navigation tools and the details bar in every front end.
  const toolbarHidden = !!dl?.toolbarHidden;
  const [selectedObject, setSelectedObject] = useState(0);
  const figureExport = useFigureExport(handle);
  const [printError, setPrintError] = useState('');
  const [saveError, setSaveError] = useState('');
  const [figCtx, setFigCtx] = useState<{ items: MenuNode[]; x: number; y: number } | null>(null);
  // Menu of a data tip under the pointer: the tip itself, or every tip of the figure.
  const [tipCtx, setTipCtx] = useState<{ tip: number; x: number; y: number } | null>(null);
  // Menu of the brush tool: edits of the brushed data of the figure.
  const [brushCtx, setBrushCtx] = useState<{ x: number; y: number } | null>(null);
  const [modeCtx, setModeCtx] = useState<{
    mode: FigureMode;
    axesHandle: number;
    focus: [number, number];
    x: number;
    y: number;
  } | null>(null);
  // What a data tip would read on the point under a resting pointer.
  const [hoverTip, setHoverTip] = useState<HoverTip | null>(null);
  const hoverTracker = useMemo(
    () =>
      createHoverTipTracker(
        (x, y) =>
          withFigureSlot(() =>
            rpc<{ hover?: unknown }>('figure.action', {
              handle,
              request: { action: 'hover', x, y },
            })
          ).then(hoverTipFromResult),
        setHoverTip
      ),
    [handle]
  );
  useEffect(() => () => hoverTracker.clear(), [hoverTracker]);
  // Standalone window: the figure Position (drawing area) captured from the first
  // display list, and a flag set once the canvas matches it. Until then the
  // resize feedback below is suppressed, so the transient too-small opening size
  // cannot overwrite the Position.
  const targetDrawSize = useRef<{ handle: number; w: number; h: number } | null>(null);
  // Host client size when the window last matched the figure: tells a user resize
  // (host changed) from a layout-only canvas change (host unchanged).
  const hostSizeWhenSized = useRef<{ w: number; h: number } | null>(null);
  const lastWindowRequestAt = useRef(0);
  const windowSized = useRef(false);
  const windowSizeAttempts = useRef(0);
  // Standalone window: the bottom left corner of the canvas in the page when the window
  // was last sized. The window moves so that this corner keeps its place on screen.
  const canvasPlace = useRef<CanvasPlace | null>(null);
  // Set from the moment the page gives its window the size of the figure until it has
  // told the host where the drawing area ended.
  const ownResize = useRef(false);
  // Standalone window: sends the window geometry to the host when it changed.
  // The host shows a new figure window on its first report, so it is sent as
  // soon as the window is sized instead of waiting for the next poll.
  const reportWindowGeometry = useRef<(() => void) | null>(null);
  const interactiveRefreshTimer = useRef<ReturnType<typeof setTimeout> | null>(null);

  // Shows the last engine frame, seen from the view the page holds during a gesture.
  const showDisplayList = () => {
    const painted = paintedDisplayListRef.current;
    if (!painted) return;
    const view = localViewRef.current;
    const displayList = (view && viewFigureLocally(painted, view)) || painted;
    displayListRef.current = displayList;
    setDl(displayList);
  };
  const acceptDisplayList = (next: FigureDisplayListResult) => {
    const hydrated = retainFigureDisplayListWebGlGeometry(next, retainedWebGlGeometryRef.current);
    paintedDisplayListRef.current = reuseStableDisplayListParts(displayListRef.current, hydrated);
    showDisplayList();
    // shown at the next frame: the end of the wait of an input sent to the engine
    requestAnimationFrame(() => noteFigureFramePresented(handle));
  };
  const viewLocally = (view: FigureLocalView | null) => {
    localViewRef.current = view;
    showDisplayList();
  };
  const viewLocallyRef = useRef(viewLocally);
  viewLocallyRef.current = viewLocally;
  // Pan and zoom gestures draw each step from the last painted frame through this host.
  const localHost = useRef<FigureLocalHost>({
    painted: () => paintedDisplayListRef.current,
    view: () => localViewRef.current,
    show: (view) => viewLocallyRef.current(view),
  }).current;
  acceptDisplayListRef.current = acceptDisplayList;
  const displayListParams = () => ({ handle });
  useEffect(() => {
    retainedWebGlGeometryRef.current.clear();
    paintedDisplayListRef.current = null;
    localViewRef.current = null;
    localHost.session = null;
    initialDisplayListLoadedRef.current = false;
    liveAnimationFrameSeenRef.current = false;
    targetDrawSize.current = null;
    windowSized.current = false;
    windowSizeAttempts.current = 0;
    canvasPlace.current = null;
    ownResize.current = false;
  }, [handle]);
  useEffect(() => {
    return () => {
      if (interactiveRefreshTimer.current !== null) {
        clearTimeout(interactiveRefreshTimer.current);
        interactiveRefreshTimer.current = null;
      }
    };
  }, [handle]);

  // A non-resizable figure (uifigure 'Resize','off') keeps its authored layout; the
  // stage scales it to fit the panel, so controls stay at their authored coordinates
  // and are not re-anchored to a different drawing area.
  const scaleToFit = dl?.resizable === false && !!dl.controlLayoutWidth && !!dl.controlLayoutHeight;
  const controlHeightOffset =
    dl && !scaleToFit ? dl.height - (dl.controlLayoutHeight ?? dl.height) : 0;
  const displayedControls = useMemo(
    () => dl?.controls?.map((control) => positionFigureControl(control, controlHeightOffset)) ?? [],
    [dl?.controls, controlHeightOffset]
  );
  // Pin the rendering size to the authored layout so the stage scale is the only
  // transform; otherwise the figure is redrawn at the panel size and its pixel
  // controls reflow to the wrong drawing area.
  useEffect(() => {
    if (!scaleToFit || !dl) return;
    if (
      Math.abs(dl.width - dl.controlLayoutWidth!) > 1 ||
      Math.abs(dl.height - dl.controlLayoutHeight!) > 1
    ) {
      setSize(dl.controlLayoutWidth!, dl.controlLayoutHeight!, true);
    }
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [scaleToFit, dl?.width, dl?.height, dl?.controlLayoutWidth, dl?.controlLayoutHeight]);
  const displayListReady = dl !== null;
  // the bars of the figure are known: its drawing area can be measured
  const layoutReady = hasFigureLayout(dl);

  // Focus the figure on its first render so WindowKeyPressFcn figures (games) get
  // keys without a click, e.g. right after Run in the Examples panel. Skipped
  // while the user types in a field (the Command Window that launched the plot).
  const panelRef = useRef<HTMLDivElement | null>(null);
  const autoFocusedRef = useRef(false);
  useEffect(() => {
    if (autoFocusedRef.current || !displayListReady || inline) return;
    const el = panelRef.current;
    if (!el || el.offsetParent === null) return;
    const active = document.activeElement;
    if (active && active !== document.body && isFigureFormTarget(active)) return;
    el.focus();
    autoFocusedRef.current = true;
  }, [displayListReady]);

  const toggleMaximize = () => {
    if (!panelApi) return;
    if (panelApi.isMaximized()) {
      panelApi.exitMaximized();
      setMaximized(false);
    } else {
      panelApi.maximize();
      setMaximized(true);
    }
  };

  useEffect(() => {
    if (!standalone) return;
    return startDetachedHeartbeat(handle);
  }, [standalone, handle]);

  // WebUI mirrors document.title to the native window title bar.
  useEffect(() => {
    if (!standalone) return;
    const previous = document.title;
    document.title = liveTitle;
    return () => {
      document.title = previous;
    };
  }, [standalone, liveTitle]);

  // Standalone window: write user move/resize back onto the figure Position
  // (pixels, bottom-origin, drawable area). JS has no window-move event, so poll
  // and also react to resize.
  useEffect(() => {
    if (!standalone) return;
    const geom = () => {
      // The Position is in logical (CSS) pixels: (w,h) is the canvas box and
      // (x,y) its bottom-left in logical screen coordinates. screenX/screenY,
      // innerWidth/innerHeight and screen.height are all CSS pixels, at any
      // display scaling.
      const box = canvasBox.current;
      let width = Math.round(box ? box.clientWidth : window.innerWidth);
      let height = Math.round(box ? box.clientHeight : window.innerHeight);
      // A canvas one pixel off the figure size is host rounding at a fractional display
      // scale: a window move must not write it back as a new figure size.
      const drawn = displayListRef.current;
      if (drawn && !figureWindowNeedsResize(drawn.width, drawn.height, width, height)) {
        width = drawn.width;
        height = drawn.height;
      }
      // The Position names the drawing area: the bars above it and the details bar
      // under it are not part of it.
      const origin = drawingAreaOrigin(
        {
          screenX: window.screenX,
          screenY: Math.round(window.screenY),
          innerHeight: window.innerHeight,
          screenHeight: Math.round(window.screen?.height ?? window.innerHeight),
        },
        box ? box.getBoundingClientRect() : null
      );
      return { ...origin, width, height };
    };
    const tick = createDrawingAreaReporter({
      measure: geom,
      frameSize: () => displayListRef.current,
      windowSized,
      ownResize,
      // A figure scaled into its canvas does not take its window back after a bar change.
      barsMoving: () => {
        const box = canvasBox.current;
        const drawn = displayListRef.current;
        if (!box || !drawn) return false;
        if (
          drawn.resizable === false &&
          !!drawn.controlLayoutWidth &&
          !!drawn.controlLayoutHeight
        ) {
          return false;
        }
        const inner = { w: window.innerWidth, h: window.innerHeight };
        return (
          windowKeptSize(hostSizeWhenSized.current, inner) &&
          figureWindowNeedsResize(
            drawn.width,
            drawn.height,
            Math.round(box.clientWidth),
            Math.round(box.clientHeight)
          )
        );
      },
      send: (message) =>
        void rpc('figure.setPosition', { handle, ...message }).catch(() => undefined),
    });
    const poll = () => tick();
    reportWindowGeometry.current = () => tick(true);
    const id = window.setInterval(poll, 350);
    window.addEventListener('resize', poll);
    return () => {
      reportWindowGeometry.current = null;
      window.clearInterval(id);
      window.removeEventListener('resize', poll);
    };
  }, [standalone, handle]);

  const printFigure = () => {
    setPrintError('');
    void openFigurePrintPreview(async () => {
      const bytes = await fetchFigureExport(
        handle,
        'svg',
        1,
        t('Printing is available when execution has finished.'),
        t('No figure received for printing.')
      );
      return new Blob([bytes], { type: 'image/svg+xml' });
    }, liveTitle).catch((error) =>
      setPrintError(error instanceof Error ? error.message : String(error))
    );
  };
  // Server-side save (png / svg / pdf by extension), by graphics handle rather
  // than figure number.
  const saveAs = async () => {
    setSaveError('');
    // the desktop chooser (the system one in a webview window), else a path typed
    const chosen = isWasmRuntime()
      ? undefined
      : await chooseSavePath({
          title: figureSaveAsLabel(),
          suggestedName: `figure-${handle}.png`,
          filters: FIGURE_EXPORT_FORMATS.map((format) => `.${format}`),
          historyKey: 'desktop.export',
        });
    if (chosen === null) return;
    const path =
      chosen === undefined
        ? await webPrompt(
            isWasmRuntime()
              ? t('Save figure to workspace (.png / .svg / .pdf):')
              : t('Save figure to file (.png / .svg / .pdf):'),
            `figure-${handle}.png`
          )
        : figureSavePath(chosen);
    if (!path) return;
    try {
      await rpc('figure.saveAs', { handle, path });
    } catch (error) {
      setSaveError(error instanceof Error ? error.message : String(error));
    }
  };

  const refresh = () => {
    const pushedFrameSeqAtIssue = pushedFrameSeqRef.current;
    fetchDisplayList(displayListParams())
      .then(
        ordered((next: FigureDisplayListResult) => {
          if (pushedFrameSeqRef.current !== pushedFrameSeqAtIssue) return;
          acceptDisplayList(next);
          // All figure refresh paths (cell runs, stale-cell runs, controls and
          // native figure updates) share this callback. Keep the inline stage
          // aligned even when the caller did not provide a Notebook token.
          const force = forceResizeAfterRefreshRef.current;
          forceResizeAfterRefreshRef.current = false;
          reloadSizeSyncRef.current?.(force);
          if (fitAfterRefreshRequestedRef.current) {
            fitAfterRefreshRequestedRef.current = false;
            void fitAfterRefreshRef.current?.();
          }
        })
      )
      .catch(() => {
        // Keep the flag set so a later retry still performs the post-refresh
        // resize if the first fetch raced the interpreter.
      });
  };
  const refreshRef = useRef(refresh);
  refreshRef.current = refresh;

  // A re-run that reuses this handle redraws the figure without changing
  // `handle`, so `reloadToken` triggers the refetch. The current frame stays until
  // the new one arrives. The initial mount is loaded by the [handle] effect.
  const reloadTokenMounted = useRef(false);
  const reloadSizeSyncRef = useRef<((force?: boolean) => void) | null>(null);
  // A Notebook rerun replaces the engine display list while keeping the
  // inline FigurePanel mounted. The immediate resize below is only a preview;
  // the authoritative resize must happen after refresh() has accepted the new
  // display list. This flag avoids forcing ordinary figure.updated refreshes.
  const forceResizeAfterRefreshRef = useRef(false);
  const fitAfterRefreshRequestedRef = useRef(false);
  const fitAfterRefreshRef = useRef<(() => Promise<void>) | null>(null);
  useEffect(() => {
    if (!reloadTokenMounted.current) {
      reloadTokenMounted.current = true;
      return;
    }
    if (inline) forceResizeAfterRefreshRef.current = true;
    refreshRef.current();
    // A Notebook rerun keeps the inline panel mounted. Its ResizeObserver
    // therefore has no geometry change to observe, even though the engine has
    // recreated the figure and reset its draw size. Re-apply the current host
    // rectangle explicitly so Run has the same sizing result as Restore view.
    if (inline) {
      const sync = () => reloadSizeSyncRef.current?.();
      sync();
      const frame = window.requestAnimationFrame(() => {
        window.requestAnimationFrame(sync);
      });
      return () => window.cancelAnimationFrame(frame);
    }
  }, [inline, reloadToken]);

  // Run all/stale executes several cells back-to-back. Fit only once after the
  // complete Notebook run, otherwise a fit action can race the next cell's
  // interpreter call and corrupt the action response.
  useEffect(() => {
    if (!inline) return;
    return onPush('notebook.run.completed', () => {
      fitAfterRefreshRequestedRef.current = true;
      refreshRef.current();
    });
  }, [inline, handle]);

  const applyViewDisplayList = (next: FigureDisplayListResult, settled: boolean) => {
    if (settled) localViewRef.current = null;
    if (isMatrixOnlyWebGlFrame(displayListRef.current, next)) {
      // The page already shows a newer view than this matrix-only frame.
      if (localViewRef.current) return;
      queueFigureWebGlAnimationFrameForHandle(handle, next.webglMeshes ?? []);
    } else acceptDisplayList(next);
  };
  const inspector = useFigureInspector(
    handle,
    acceptDisplayList,
    inspectorOpen || (detailsVisible && !toolbarHidden)
  );
  const inspectTarget = selectedObject || inspector.point?.objectHandle || 0;
  const inspectorModel = useInspectorModel(handle, inspectTarget, inspectorOpen);
  const uihtmlAnchorRef = useRef<HTMLDivElement | null>(null);
  // the answer of the engine, for a caller that reads it (the start of a mode gesture)
  const afterRotation = (request: Record<string, unknown>): Promise<FigureActionResult | null> =>
    navigation.finishRotation().then((active) => (active ? inspector.action(request) : null));
  const flushWheel = useFigureWheelZoom(
    handle,
    uihtmlAnchorRef,
    dl,
    inspector.setAxesHandle,
    afterRotation,
    () => refreshRef.current(),
    localHost
  );
  // Insert gallery: an annotation being drawn, a text being typed in place; an
  // insertion and the typing of its text make one step of the history.
  const [placing, setPlacing] = useState<AnnotationItem | null>(null);
  const [textEdit, setTextEdit] = useState<FigureTextEdit | null>(null);
  const insertSteps = useRef(0);
  const insertItem = async (item: string, extra: Record<string, unknown> = {}) => {
    const group = `insert-${++insertSteps.current}`;
    const result = await inspector.action({
      action: 'insert',
      item,
      historyGroup: group,
      ...extra,
    });
    if (result?.edit) setTextEdit({ ...result.edit, group });
  };
  const editTextAt = async (x: number, y: number) => {
    const result = await inspector.action({ action: 'textat', x, y });
    if (!result?.edit) return false;
    setPlacing(null);
    setTextEdit({ ...result.edit, group: `insert-${++insertSteps.current}` });
    return true;
  };
  const inspectorAction = inspector.action;
  const loadInsertState = useCallback(
    (): Promise<InsertState | null> =>
      inspectorAction({ action: 'insertstate' }).then((result) => result?.insert ?? null),
    [inspectorAction]
  );
  const insertGallery = {
    loadState: loadInsertState,
    insert: (item: string) => insertItem(item),
    annotate: (item: AnnotationItem) => {
      setTextEdit(null);
      setPlacing(item);
    },
  };
  const editMenu = useFigureEditMenu(
    (request) => figureAction(request),
    () => void rpc('figure.close', { handle }).catch(() => undefined)
  );
  const figureAction = (request: Record<string, unknown>) => {
    flushWheel();
    const compactView = request.compactView === true;
    if (interactiveRefreshTimer.current !== null) {
      clearTimeout(interactiveRefreshTimer.current);
      interactiveRefreshTimer.current = null;
    }
    const promise = afterRotation(request);
    if (compactView) {
      // Compact pan/zoom frames update only the retained WebGL matrices. Once
      // the pointer settles, fetch one complete frame so axes, ticks and labels
      // catch up without serialising them for every pointer event.
      interactiveRefreshTimer.current = setTimeout(() => {
        interactiveRefreshTimer.current = null;
        refreshRef.current();
      }, 180);
    }
    return promise;
  };
  // A right click in the zoom, pan or rotation mode: the inverse zoom, the ContextMenu
  // of the mode object, or the menu of the mode.
  const openModeMenu = (
    mode: FigureMode,
    rect: { left: number; top: number; width: number; height: number },
    x: number,
    y: number
  ) => {
    if (!dl || rect.width <= 0 || rect.height <= 0) return;
    const picked = pickRotatableAxes(dl.rotatableAxes, rect, x, y);
    const axesHandle = picked?.handle ?? inspector.axesHandle;
    const [left, top, width, height] = picked?.rect ?? [0, 0, 1, 1];
    const focus: [number, number] = [
      width > 0 ? ((x - rect.left) / rect.width - left) / width : 0.5,
      height > 0 ? ((y - rect.top) / rect.height - top) / height : 0.5,
    ];
    void figureAction({ action: 'modemenu', mode, axesHandle }).then((result) => {
      const answer = result as ModeMenuAnswer | null;
      if (answer?.inverse) {
        const zoomOut = modeMenuRequest('zoom', MODE_MENU_ZOOM_OUT, axesHandle, focus);
        if (zoomOut) void figureAction(zoomOut);
      } else if (answer?.menuHandle !== undefined) {
        contextMenuOpen(answer.menuHandle, handle);
        setFigCtx({ items: menuNodes(answer.items), x, y });
      } else {
        setModeCtx({ mode, axesHandle, focus, x, y });
      }
    });
  };
  fitAfterRefreshRef.current = async () => {
    // `CurrentAxes` is not guaranteed to be scalar (notably for a freshly
    // recreated Notebook figure). Passing axesHandle=0 makes the Nelson
    // macro operate on that handle-array and raises conversionNotSupported.
    // Use the explicit axes handles reported by the display list instead.
    const axes = displayListRef.current?.rotatableAxes ?? [];
    for (const axis of axes) {
      await figureAction({ action: 'fit', axesHandle: axis.handle });
    }
  };
  useFigurePinch(handle, uihtmlAnchorRef, dl, inspector.setAxesHandle, figureAction, localHost);
  const navigation = useFigureNavigation({
    handle,
    dl,
    displayListParams,
    apply: applyViewDisplayList,
    viewLocally,
    axes: inspector.axes,
    selectAxes: inspector.setAxesHandle,
    action: figureAction,
    refreshProperties: inspector.refresh,
    localHost,
  });
  const {
    tool,
    setTool,
    startDrag,
    startPan,
    beginModeless,
    cancelDrag,
    rotationReadout,
    rotationBox,
  } = navigation;
  const interaction = useFigureInteractionController({
    handle,
    mode: tool !== 'inspect',
    textEdit: !!textEdit,
    blockingInput: !!dl?.blockingInput,
  });
  const annotationDrag = useAnnotationDrag({
    shapes: dl?.annotations,
    enabled: (tool === 'inspect' || tool === 'edit') && !toolbarHidden && !placing,
    place: (handle, position) => {
      void inspector.action({
        action: 'insert',
        item: 'place',
        handle,
        position,
        historyGroup: `insert-${++insertSteps.current}`,
      });
    },
    select: (handle) => {
      void inspector.action({ action: 'selectannotation', handle });
    },
    remove: (handles) => {
      // the selected annotations go in one step of the history
      const historyGroup = `insert-${++insertSteps.current}`;
      void (async () => {
        for (const handle of handles)
          await inspector.action({ action: 'insert', item: 'remove', handle, historyGroup });
      })();
    },
  });
  useEffect(() => {
    if (inspector.point?.found && inspector.point.objectHandle)
      setSelectedObject(inspector.point.objectHandle);
  }, [inspector.point]);
  // inspect(obj) / inspect('-close') from the command line arrives through the
  // one-shot inspector channel in the figure state.
  useEffect(() => {
    const channel = inspector.state?.inspector;
    if (!channel) return;
    if (channel.target >= 0) {
      if (!inspectorOpen) changePreference('properties', true);
      setSelectedObject(channel.target);
    } else if (channel.close && inspectorOpen) {
      changePreference('properties', false);
    }
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [inspector.state?.inspector]);
  const quick = useFigureQuickActions({
    handle,
    dl,
    axes: inspector.axes,
    setTool,
    selectAxes: inspector.setAxesHandle,
    action: figureAction,
    tool,
    point: inspector.point,
  });
  useEffect(() => {
    inspector.clearPoint();
  }, [tool, dl?.width, dl?.height, inspector.clearPoint]);

  useEffect(() => {
    let active = true;
    // A native figure window can mount while the creating command still owns
    // the interpreter. Retry the initial idempotent read so that one early
    // "still starting"/"not available" reply cannot leave the window on its
    // placeholder forever.
    const loadInitialDisplayList = async () => {
      // Give a running drawnow animation time to publish its first frame. Its
      // creating command still owns the interpreter, so an immediate snapshot
      // RPC can occupy a WebUI request indefinitely and delay control actions.
      // Static figures do not publish figure.frame and take the normal RPC path.
      // An interpreter at its prompt runs no animation: no need to wait.
      if (!engineIdleAtOpen) {
        await new Promise((resolve) => window.setTimeout(resolve, 250));
      }
      const hasStableParts = hasNonEmptyStableParts(displayListRef.current);
      if (!active || (liveAnimationFrameSeenRef.current && hasStableParts)) {
        return;
      }
      const accept = ordered(acceptDisplayList);
      await loadInitialFigureSnapshot(
        () => fetchDisplayList(displayListParams()),
        (next) => {
          accept(next);
          initialDisplayListLoadedRef.current = true;
        },
        () => active
      );
    };
    void loadInitialDisplayList();
    const offUpdated = onPush('figure.updated', (p) => {
      if ((p as { handle?: number }).handle === handle) refresh();
    });
    // A frame named pixels this page never received (pushed before it connected):
    // fetch the full display list, at most once a second.
    let lastPayloadRefresh = 0;
    const offPayloadMissing = onPush('figure.payloadMissing', (p) => {
      if ((p as { handle?: number }).handle !== handle) return;
      const now = Date.now();
      if (now - lastPayloadRefresh < 1000) return;
      lastPayloadRefresh = now;
      const pushedFrameSeqAtIssue = pushedFrameSeqRef.current;
      // The fetch stores the pixels in the image cache. A newer pushed frame keeps
      // priority: re-apply it, now hydrated from that cache.
      fetchDisplayList(displayListParams())
        .then((next) => {
          if (!active) return;
          const latest = displayListRef.current;
          if (pushedFrameSeqRef.current === pushedFrameSeqAtIssue || !latest) {
            acceptDisplayList(next);
          } else {
            acceptDisplayList(hydrateFigureImages(latest));
          }
        })
        .catch(() => undefined);
    });
    // drawnow frames arrive already rendered: apply them directly, since a
    // re-fetch would block until the script yields.
    const offFrame = onPush('figure.frame', (p) => {
      const f = p as { handle?: number; displayList?: FigureDisplayListResult };
      if (f.handle !== handle || !f.displayList) return;
      pushedFrameSeqRef.current += 1;
      const frame = retainFigureDisplayListWebGlGeometry(
        f.displayList,
        retainedWebGlGeometryRef.current
      );
      if (hasNonEmptyStableParts(frame)) {
        liveAnimationFrameSeenRef.current = true;
      }
      // A long-running script can keep the interpreter busy before the initial
      // RPC snapshot executes. Ignore compact startup frames until the periodic
      // full animation frame establishes every retained WebGL buffer.
      if (!initialDisplayListLoadedRef.current) {
        if (frame.webglMeshes?.length && !hasCompleteFigureWebGlGeometry(frame.webglMeshes)) {
          return;
        }
        initialDisplayListLoadedRef.current = true;
      }
      // A grid array this page never received (missed frame): reload the whole figure.
      if (!hasCompleteFigureSurfaceGrids(frame.surfaceGrids)) {
        refresh();
        return;
      }
      const matrixOnlyFrame = isMatrixOnlyWebGlFrame(displayListRef.current, frame);
      if (frame.matrixOnly && !matrixOnlyFrame) {
        refresh();
        return;
      }
      if (matrixOnlyFrame) {
        queueFigureWebGlAnimationFrameForHandle(handle, frame.webglMeshes ?? []);
      } else {
        animationFrameQueueRef.current.push(frame);
      }
    });
    return () => {
      active = false;
      animationFrameQueueRef.current.cancel();
      offUpdated();
      offPayloadMissing();
      offFrame();
    };
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [handle]);

  // Resize sync: tell the engine to resize the figure (updates its Position) and
  // repaint from the returned draw list. Coalesced; no-op resizes are skipped.
  const canvasBox = useRef<HTMLDivElement>(null);
  // Live panel size, updated on every ResizeObserver tick. During a Dockview sash
  // drag the engine round-trip lags far behind the pointer, so the stage below is
  // CSS-scaled to this size as an instant preview; the debounced engine resize
  // then repaints crisp.
  const [box, setBox] = useState<{ w: number; h: number } | null>(null);
  const sizeDebounce = useRef<ReturnType<typeof setTimeout> | null>(null);
  const sizeJob = useRef<{ pending: boolean; queued: [number, number] | null; last: string }>({
    pending: false,
    queued: null,
    last: '',
  });
  const resizeFrame = useRef<number | null>(null);

  // A live result can replace the display list without changing the inline
  // wrapper geometry. ResizeObserver is intentionally asynchronous and may
  // therefore leave one paint with the old draw-list size. Capture the host
  // rectangle before that paint so the stage is scaled immediately; the normal
  // resize observer still performs the crisp engine resize afterwards.
  useLayoutEffect(() => {
    if (!inline || !displayListReady) return;
    const el = canvasBox.current;
    if (!el) return;
    const w = Math.round(el.clientWidth);
    const h = Math.round(el.clientHeight);
    if (w <= 10 || h <= 10) return;
    setBox((previous) => (previous?.w === w && previous.h === h ? previous : { w, h }));
  }, [inline, displayListReady, dl?.width, dl?.height, reloadToken]);

  const setSize = (w: number, h: number, force = false) => {
    const key = `${w}x${h}`;
    if (!force && key === sizeJob.current.last) return;
    if (sizeJob.current.pending) {
      sizeJob.current.queued = [w, h];
      return;
    }
    sizeJob.current.pending = true;
    sizeJob.current.last = key;
    // baseWidth/baseHeight: the frame this canvas was measured against, read when the request
    // leaves. The engine drops the report when a script resized the figure meanwhile.
    withFigureSlot(() =>
      rpc<FigureDisplayListResult>('figure.setSize', {
        ...displayListParams(),
        width: w,
        height: h,
        baseWidth: displayListRef.current?.width ?? 0,
        baseHeight: displayListRef.current?.height ?? 0,
      })
    )
      .then(ordered(acceptDisplayList))
      .catch(() => {
        // A Notebook can finish a draw while the interpreter is still
        // servicing the panel's previous resize request. Do not remember a
        // failed size as if it had been applied; the next explicit sync must
        // be allowed to retry it.
        if (sizeJob.current.last === key) sizeJob.current.last = '';
      })
      .finally(() => {
        sizeJob.current.pending = false;
        const q = sizeJob.current.queued;
        if (q) {
          sizeJob.current.queued = null;
          setSize(q[0], q[1], true);
        }
      });
  };
  reloadSizeSyncRef.current = (force = true) => {
    const el = canvasBox.current;
    if (!el) return;
    const w = Math.round(el.clientWidth);
    const h = Math.round(el.clientHeight);
    if (w <= 10 || h <= 10) return;
    setBox({ w, h });
    if (scaleToFit) return;
    // A standalone window still being sized keeps the figure size: refetch the list at it.
    const sizing =
      standalone && (!windowSized.current || Date.now() - lastWindowRequestAt.current < 1500);
    if (sizing && dl) {
      setSize(dl.width, dl.height, force);
      return;
    }
    setSize(w, h, force);
  };
  // uihtml pages live in iframes owned by uihtmlHost, outside React's control
  // list and this panel: moving an iframe in the DOM reloads its document, the
  // control list reorders whenever the figure's children do, and the dock removes
  // an unselected tab's content from the document. The stage below is only the
  // rectangle those iframes are aligned with.
  const figureMouse = useFigureMouse(
    handle,
    uihtmlAnchorRef,
    dl,
    () => !!dl?.hasScrollWheelCallback
  );
  const uihtmlBridge = useRef<UiHtmlBridge>({
    pull: (h) =>
      rpc('uihtml.pull', { handle: h }) as Promise<{
        dataJson: string;
        revision: number;
        events: { name: string; data: string }[];
      }>,
    push: (h, envelope) =>
      withFigureSlot(() => rpc('uicontrol.action', { handle: h, value: 0, text: envelope }))
        .then(() => refresh())
        .catch(() => undefined),
    fileUrl:
      typeof __NELSON_WASM__ !== 'undefined' && __NELSON_WASM__ ? undefined : (h) => `/uihtml/${h}`,
  });

  useEffect(() => installUiHtmlMessageBridge(), []);

  // The pages outlive this component, so they are handed back only when the
  // figure itself goes away.
  useEffect(() => {
    retainUiHtmlHosts(handle);
    return () => releaseUiHtmlHosts(handle);
  }, [handle]);

  useEffect(() => {
    syncUiHtmlHosts(handle, uihtmlAnchorRef.current, displayedControls, uihtmlBridge.current);
  }, [handle, displayedControls]);

  const controlAction = useCallback((control: UIControl, value: number, text: string) => {
    withFigureSlot(() => rpc('uicontrol.action', { handle: control.handle, value, text }))
      .then(() => refreshRef.current())
      .catch(() => undefined);
  }, []);

  // A uimenu selection uses the same action RPC; the bridge dispatches by handle
  // to the GOMenu and enqueues its MenuSelectedFcn.
  const controlButtonDown = useCallback((control: UIControl, button: number) => {
    withFigureSlot(() =>
      rpc('uicontrol.action', {
        handle: control.handle,
        value: button,
        text: CONTROL_BUTTON_DOWN_ACTION,
      })
    ).catch(() => undefined);
  }, []);
  const contextMenuOpen = useCallback((menuHandle: number, controlHandle: number) => {
    withFigureSlot(() =>
      rpc('uicontrol.action', { handle: menuHandle, value: 1, text: String(controlHandle) })
    ).catch(() => undefined);
  }, []);
  const menuSelect = useCallback((menuHandle: number) => {
    withFigureSlot(() => rpc('uicontrol.action', { handle: menuHandle, value: 0, text: '' }))
      .then(() => refreshRef.current())
      .catch(() => undefined);
  }, []);

  // Keep the native standalone window aligned with the figure Position. This is
  // also needed after SizeChangedFcn constrains a user resize and returns a draw
  // size different from the current canvas.
  useEffect(() => {
    if (!standalone || !layoutReady) return;
    const current = displayListRef.current;
    const el = canvasBox.current;
    if (!current || !el) return;
    const canvasWidth = Math.round(el.clientWidth);
    const canvasHeight = Math.round(el.clientHeight);
    targetDrawSize.current = { handle, w: current.width, h: current.height };
    // The host is told where the drawing area ends, whichever way the window takes this size.
    ownResize.current = true;
    if (figureWindowNeedsResize(current.width, current.height, canvasWidth, canvasHeight)) {
      windowSized.current = false;
      windowSizeAttempts.current = 0;
      // The engine now asks for a new size (script Position): drop a canvas size
      // still waiting to be pushed back, or it would undo that request.
      if (sizeDebounce.current) {
        clearTimeout(sizeDebounce.current);
        sizeDebounce.current = null;
      }
      if (resizeFrame.current !== null) {
        window.cancelAnimationFrame(resizeFrame.current);
        resizeFrame.current = null;
      }
      // A script Position change leaves the canvas untouched, so the ResizeObserver
      // never fires: request the first host resize here, the observer converges it.
      if (!window.opener) {
        const dpr = window.devicePixelRatio || 1;
        const chromeW = Math.max(0, window.innerWidth - canvasWidth);
        const chromeH = Math.max(0, window.innerHeight - canvasHeight);
        const width = Math.round((current.width + chromeW) * dpr);
        const height = Math.round((current.height + chromeH) * dpr);
        // The Position names the bottom left corner of the drawing area: the window
        // moves with the resize so that this corner stays where it is.
        const place = canvasPlaceOf(el, current.height);
        const shift = canvasShift(canvasPlace.current, place);
        if (canvasPlace.current) canvasPlace.current = place;
        lastWindowRequestAt.current = Date.now();
        void rpc('figure.setWindowSize', { handle, width, height, ...shift }).catch(
          () => undefined
        );
      }
    } else {
      windowSized.current = true;
      // The window matches the figure as it is: a later change of the canvas alone is
      // then a bar that appeared or went, not a resize by the user.
      hostSizeWhenSized.current = { w: window.innerWidth, h: window.innerHeight };
      canvasPlace.current = canvasPlaceOf(el, current.height);
      runOncePainted(reportWindowGeometry);
    }
  }, [standalone, layoutReady, handle, dl?.width, dl?.height]);

  // Size the host window so the canvas equals the figure Position, and keep the
  // figure size in sync with later user resizes. One ResizeObserver drives both:
  // requestAnimationFrame is throttled when the window is unfocused and would
  // stall the sizing.
  //
  // The drawing area is the Position plus chrome. Only the frontend knows the
  // device pixel ratio and its toolbar/menu height, so it measures both and asks
  // the host for (Position + chrome) x dpr, iterating (the observer re-fires
  // after each host resize) until the canvas box matches the Position.
  useEffect(() => {
    if (!displayListReady) return;
    const el = canvasBox.current;
    if (!el || typeof ResizeObserver === 'undefined') return;
    const MAX_SIZE_ATTEMPTS = 25;
    const driveStandaloneWindowSize = (w: number, h: number): boolean => {
      // Returns true while it is still driving the host size (caller must not
      // also run the figure.setSize feedback, which would fight it).
      const target = targetDrawSize.current;
      if (!target || target.handle !== handle) return false;
      const dw = w - target.w;
      const dh = h - target.h;
      // the corner of the canvas once it has the height of the figure
      const place = canvasPlaceOf(el, target.h);
      if (Math.abs(dw) <= 1 && Math.abs(dh) <= 1) {
        windowSized.current = true;
        hostSizeWhenSized.current = { w: window.innerWidth, h: window.innerHeight };
        canvasPlace.current = place;
        runOncePainted(reportWindowGeometry);
        return false;
      }
      if (windowSizeAttempts.current >= MAX_SIZE_ATTEMPTS) {
        // Stop retrying but let move/resize tracking resume, without re-driving.
        windowSized.current = true;
        hostSizeWhenSized.current = null;
        // the host learns the size the window could take
        runOncePainted(reportWindowGeometry);
        return false;
      }
      windowSizeAttempts.current += 1;
      // A window already in place moves with the resize, so the bottom left corner of
      // the drawing area stays where the figure Position says: when a bar above it
      // appears or goes, and when the figure takes a new size.
      const shift = canvasShift(canvasPlace.current, place);
      if (canvasPlace.current) canvasPlace.current = place;
      if (window.opener) {
        // Browser popup fallback: resizeBy adjusts the outer window and the
        // canvas box moves with it, so it needs neither dpr nor chrome.
        window.resizeBy(-dw, -dh);
        if (shift.shiftX !== 0 || shift.shiftY !== 0) {
          window.moveBy(Math.round(shift.shiftX), Math.round(shift.shiftY));
        }
      } else {
        // Native window: client area = drawing area plus panel chrome, in
        // physical pixels.
        const dpr = window.devicePixelRatio || 1;
        const chromeW = Math.max(0, window.innerWidth - w);
        const chromeH = Math.max(0, window.innerHeight - h);
        const width = Math.round((target.w + chromeW) * dpr);
        const height = Math.round((target.h + chromeH) * dpr);
        lastWindowRequestAt.current = Date.now();
        void rpc('figure.setWindowSize', { handle, width, height, ...shift }).catch(
          () => undefined
        );
      }
      return true;
    };
    const syncSize = () => {
      const w = Math.round(el.clientWidth);
      const h = Math.round(el.clientHeight);
      // Track the canvas size first: the last observation may arrive while the host
      // window is still being driven, and the stage must still follow it.
      if (w > 10 && h > 10) setBox({ w, h });
      // Without the bars of the figure, the size of its drawing area is not the one
      // to give the engine or the window.
      if (!layoutReady) return;
      // A collapsed canvas (wrapped toolbar) still drives the host window back; figure.setSize
      // stays suppressed meanwhile so the too-small opening canvas cannot shrink the figure.
      if (standalone && !windowSized.current) {
        if (driveStandaloneWindowSize(w, h)) return;
      }
      if (w <= 10 || h <= 10) return;
      // A non-resizable figure is scaled to fit by the stage, not redrawn at the
      // panel size: never push the panel size back as the figure size.
      if (scaleToFit) return;
      // Canvas drift with an unchanged host window (toolbar rewrap) is layout, not a user
      // resize: drive the window back instead of shrinking the figure to the canvas.
      const hostUnchanged = windowKeptSize(hostSizeWhenSized.current, {
        w: window.innerWidth,
        h: window.innerHeight,
      });
      // A size this page just asked the host for is still settling: not a user resize.
      const ownResizeSettling = Date.now() - lastWindowRequestAt.current < 1500;
      if (
        standalone &&
        dl &&
        (hostUnchanged || ownResizeSettling) &&
        figureWindowNeedsResize(dl.width, dl.height, w, h)
      ) {
        // Settling retries keep their attempt budget so they cannot loop forever.
        if (hostUnchanged) windowSizeAttempts.current = 0;
        if (windowSizeAttempts.current < MAX_SIZE_ATTEMPTS) {
          targetDrawSize.current = { handle, w: dl.width, h: dl.height };
          windowSized.current = false;
          ownResize.current = true;
          driveStandaloneWindowSize(w, h);
        }
        return;
      }
      // A resize by the user leaves the canvas where the page lays it out.
      if (standalone && windowSized.current) canvasPlace.current = canvasPlaceOf(el);
      if (dl && figureWindowNeedsResize(dl.width, dl.height, w, h)) {
        if (sizeDebounce.current) clearTimeout(sizeDebounce.current);
        if (resizeFrame.current !== null) window.cancelAnimationFrame(resizeFrame.current);
        resizeFrame.current = window.requestAnimationFrame(() => {
          resizeFrame.current = window.requestAnimationFrame(() => {
            resizeFrame.current = null;
            setSize(w, h, true);
          });
        });
        return;
      }
      if (sizeDebounce.current) clearTimeout(sizeDebounce.current);
      // The host window is sized in physical pixels: at a fractional display scale its canvas
      // lands one pixel off the figure size. That is rounding, not a resize to report.
      if (standalone && dl && (w !== dl.width || h !== dl.height)) return;
      sizeDebounce.current = setTimeout(() => setSize(w, h), standalone ? 40 : 120);
    };
    const ro = new ResizeObserver(syncSize);
    ro.observe(el);
    syncSize();
    // Liveness backstop: if the host never honors the resize (so the observer
    // never re-fires to converge), release the gate anyway so later user resizes
    // still reach figure.setSize.
    const backstop =
      standalone && !windowSized.current
        ? window.setTimeout(() => {
            windowSized.current = true;
            runOncePainted(reportWindowGeometry);
          }, 3000)
        : undefined;
    return () => {
      ro.disconnect();
      if (backstop) window.clearTimeout(backstop);
      if (sizeDebounce.current) clearTimeout(sizeDebounce.current);
      if (resizeFrame.current !== null) {
        window.cancelAnimationFrame(resizeFrame.current);
        resizeFrame.current = null;
      }
    };
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [handle, displayListReady, layoutReady, standalone, dl?.width, dl?.height, scaleToFit]);

  // MenuBar 'figure': File, Edit, View, Insert, Tools and Help before the menus of the user
  const menuActions: DefaultMenuActions = {
    saveAs: () => void saveAs(),
    exportPng: () => void figureExport.exportFigure('png', 1, false),
    print: printFigure,
    close: () => void rpc('figure.close', { handle }).catch(() => undefined),
    undo: () => void figureAction({ action: 'undo' }),
    redo: () => void figureAction({ action: 'redo' }),
    canUndo: !!inspector.state?.canUndo,
    canRedo: !!inspector.state?.canRedo,
    copyFigure: () => void figureExport.copyFigure(),
    properties: () => changePreference('properties', true),
    detailsVisible,
    toggleDetails: () => changePreference('details', !detailsVisible),
    insert: (item) => void insertGallery.insert(item),
    annotate: insertGallery.annotate,
    tool,
    zoomOut: dl?.interactionMode?.direction === 'out',
    setTool,
    action: (request) => void figureAction(request),
    figureToolbar: !toolbarHidden,
    hasAxes: dl?.hasAxes !== false,
    is3d: !!dl?.is3d,
  };
  const liveActions = useRef(menuActions);
  liveActions.current = menuActions;
  // built again only when the menus or what they show checked or disabled change
  const defaultMenuTree = dl?.defaultMenus ? dl.defaultMenuTree : null;
  const defaultMenus = useMemo(
    () =>
      defaultMenuTree === null
        ? null
        : figureDefaultMenus(liveMenuActions(liveActions), defaultMenuTree),
    [
      defaultMenuTree,
      menuActions.canUndo,
      menuActions.canRedo,
      menuActions.detailsVisible,
      menuActions.tool,
      menuActions.zoomOut,
      menuActions.figureToolbar,
      menuActions.hasAxes,
      menuActions.is3d,
    ]
  );
  const userMenus = dl?.menus;
  const menuBar = useMemo(
    () => figureMenuBarMenus(defaultMenus?.menus, userMenus, !!inline),
    [defaultMenus, userMenus, inline]
  );
  const runMenu = (menuHandle: number) => {
    if (!defaultMenus?.run(menuHandle)) menuSelect(menuHandle);
  };
  // Ctrl+key (Cmd+key) runs the item of the menu bar whose Accelerator is that key
  const accelerators = useFigureMenuAccelerators({
    standalone: !!standalone,
    panel: panelRef,
    userMenus,
    menuBar,
    run: runMenu,
  });
  // the menu bar of the system takes the menus of a figure window when the host has one
  const nativeMenu = figureUsesNativeMenu(!!standalone);
  useFigureNativeMenu(nativeMenu, menuBar, accelerators.fromMenu);

  return (
    <div
      ref={panelRef}
      className="figure-panel"
      aria-busy={inspector.pending}
      tabIndex={0}
      onMouseDown={(event) => {
        const target = event.target as HTMLElement;
        if (!target.closest('button, input, select, textarea, [contenteditable="true"]')) {
          event.currentTarget.focus();
        }
      }}
      onKeyDown={(event) => {
        // an accelerator of the menu bar comes before the keys of the figure, whose key
        // callbacks receive the key first
        if (accelerators.key(event, () => quick.key(event, true, true))) return;
        // in plot edit mode, Delete deletes the selected objects, an arrow moves them,
        // Ctrl+Z and Ctrl+Y undo and redo
        if (tool === 'edit' && !isFigureFormTarget(event.target)) {
          const request = editKeyRequest(event, [dl?.width ?? 0, dl?.height ?? 0]);
          if (request) {
            event.preventDefault();
            void figureAction(request);
            return;
          }
        }
        // Delete removes the selected annotations before a data tip
        if (!isFigureFormTarget(event.target) && annotationDrag.key(event)) return;
        quick.key(event, true);
      }}
      onKeyUp={(event) => quick.key(event, false)}
      onBlur={quick.blur}
    >
      {/* the menu bar is the first row of the window, above the toolbars */}
      {!nativeMenu && menuBar.length > 0 && <FigureMenuBar menus={menuBar} onSelect={runMenu} />}
      <FigureToolbar
        is3d={!!dl?.is3d}
        view={(inspectorOpen || detailsVisible ? inspector.axes?.View : undefined) ?? dl?.view}
        detailsVisible={detailsVisible}
        toggleDetails={() => changePreference('details', !detailsVisible)}
        toolbarHidden={toolbarHidden}
        rowHidden={!!standalone && toolbarHidden}
        inspectorOpen={inspectorOpen}
        toggleInspector={() => changePreference('properties', !inspectorOpen)}
        insertGallery={toolbarHidden ? undefined : insertGallery}
        editMode={tool === 'edit'}
        toggleEdit={toolbarHidden ? undefined : () => setTool(tool === 'edit' ? 'inspect' : 'edit')}
        canUndo={inspector.state?.canUndo}
        canRedo={inspector.state?.canRedo}
        maximized={maximized}
        toggleMaximize={!standalone && panelApi ? toggleMaximize : undefined}
        onAction={(request) => {
          void figureAction(request);
        }}
        exportFigure={figureExport.exportFigure}
        exporting={figureExport.exporting}
        saveAsLabel={figureSaveAsLabel()}
        saveAs={() => {
          void saveAs();
        }}
        print={printFigure}
        copyFigure={() => {
          void figureExport.copyFigure();
        }}
        refresh={refresh}
        detachLabel={
          inline && onPopOut
            ? t('Open in figure window')
            : !standalone
              ? t('Undock (separate window)')
              : t('Dock into desktop')
        }
        detach={() => {
          if (inline && onPopOut) onPopOut();
          else if (!standalone) undockFigure(handle, liveTitle);
          else if (window.opener) window.close();
          else void rpc('figure.dock', { handle }).catch(() => undefined);
        }}
      />
      {dl?.toolbars && dl.toolbars.length > 0 && (
        <FigureToolbars toolbars={dl.toolbars} onSelect={menuSelect} />
      )}
      <div className="figure-workspace-content">
        <div
          className="figure-panel__canvas"
          ref={canvasBox}
          // ginput, rbbox and the waits for a press: the crosshair over the figure
          style={{
            cursor: dl?.blockingInput ? 'crosshair' : figurePointerCursor(dl?.pointer),
          }}
          onContextMenu={(e) => {
            const stage = uihtmlAnchorRef.current;
            if (!dl || !stage) return;
            const tip = dataTipMenuTargetAt(
              dl.rotatableAxes,
              stage.getBoundingClientRect(),
              e.clientX,
              e.clientY
            );
            if (tip) {
              e.preventDefault();
              const { clientX, clientY } = e;
              // the ContextMenu of the tip, the menu the data tips share; the short menu
              // of the page while the engine runs a script
              if (isEngineBusy()) {
                setTipCtx({ tip: tip.handle, x: clientX, y: clientY });
                return;
              }
              void figureAction({ action: 'objectmenu', objectHandle: tip.handle }).then(
                (result) => {
                  const target = objectMenuTarget(result);
                  if (!target || target.items.length === 0) {
                    setTipCtx({ tip: tip.handle, x: clientX, y: clientY });
                    return;
                  }
                  if (target.menuHandle !== undefined) {
                    contextMenuOpen(target.menuHandle, target.objectHandle);
                  }
                  setFigCtx({ items: target.items, x: clientX, y: clientY });
                }
              );
              return;
            }
            const mode = dl.interactionMode?.mode;
            if (mode === 'zoom' || mode === 'pan' || mode === 'rotate') {
              e.preventDefault();
              openModeMenu(mode, stage.getBoundingClientRect(), e.clientX, e.clientY);
              return;
            }
            if (tool === 'brush') {
              e.preventDefault();
              setBrushCtx({ x: e.clientX, y: e.clientY });
              return;
            }
            const rect = stage.getBoundingClientRect();
            const { clientX, clientY } = e;
            if (tool === 'edit' && rect.width > 0 && rect.height > 0) {
              // the plot edit mode: the editing menu of the object under the pointer
              e.preventDefault();
              editMenu.open(dl, rect, clientX, clientY);
              return;
            }
            // the engine finds the object under the pointer and the first menu up its
            // parents; while it runs a script, the menus of the axes and the figure
            const shown = (target: ObjectMenuTarget | null) => {
              if (!target) return;
              if (target.menuHandle !== undefined) {
                contextMenuOpen(target.menuHandle, target.objectHandle);
              }
              if (target.items.length > 0) {
                setFigCtx({ items: target.items, x: clientX, y: clientY });
              }
            };
            if (isEngineBusy() || rect.width <= 0 || rect.height <= 0) {
              const target = canvasContextMenu(dl, handle, rect, clientX, clientY);
              if (!target) return;
              e.preventDefault();
              shown(target);
              return;
            }
            e.preventDefault();
            void figureAction(objectMenuRequest(dl, rect, clientX, clientY)).then((result) =>
              shown(objectMenuTarget(result))
            );
          }}
        >
          {dl ? (
            // The stage holds the canvas and the uicontrol overlay at the
            // engine-rendered size; scaling it (instead of its children) keeps
            // the overlay aligned during the resize preview.
            <div
              style={{
                position: 'absolute',
                left: 0,
                top: 0,
                width: dl.width,
                height: dl.height,
                transformOrigin: '0 0',
                cursor: annotationDrag.cursor,
                transform:
                  box && (box.w !== dl.width || box.h !== dl.height)
                    ? `scale(${box.w / dl.width}, ${box.h / dl.height})`
                    : undefined,
              }}
              ref={uihtmlAnchorRef}
              data-figure-stage=""
              {...figureMouse}
              onMouseMoveCapture={(event) => {
                quick.move(event);
                annotationDrag.hover(event);
                // A pointer resting on a point of a chart shows its data tip, until it moves
                // off; a pinned tip under it, a press or another tool shows nothing.
                const rect = event.currentTarget.getBoundingClientRect();
                const axis =
                  tool === 'inspect' &&
                  event.buttons === 0 &&
                  (event.target as HTMLElement).tagName === 'CANVAS'
                    ? hitFigureAxes(dl.rotatableAxes, rect, event.clientX, event.clientY)
                    : null;
                if (
                  !axis ||
                  axis.interactive === false ||
                  axis.datatips === false ||
                  dataTipAt(dl.rotatableAxes, rect, event.clientX, event.clientY) ||
                  rect.width <= 0 ||
                  rect.height <= 0
                ) {
                  hoverTracker.clear();
                  return;
                }
                hoverTracker.move(
                  ((event.clientX - rect.left) / rect.width) * dl.width,
                  dl.height - ((event.clientY - rect.top) / rect.height) * dl.height
                );
              }}
              onMouseLeave={() => {
                hoverTracker.clear();
                quick.leave();
              }}
              onDoubleClick={(event) => {
                const rect = event.currentTarget.getBoundingClientRect();
                const x = (event.clientX - rect.left) / Math.max(1, rect.width);
                const y = 1 - (event.clientY - rect.top) / Math.max(1, rect.height);
                // a title, a label or the text of an annotation opens for editing
                const editable =
                  tool === 'inspect' && !toolbarHidden && isFigureDrawingTarget(event.target);
                quick.doubleClick(event, editable ? () => editTextAt(x, y) : undefined);
              }}
              onMouseDownCapture={(event) => {
                flushWheel();
                hoverTracker.clear();
                const rect = event.currentTarget.getBoundingClientRect();
                const onDrawing = (event.target as HTMLElement).tagName === 'CANVAS';
                let cancel: (() => void) | undefined;
                // The priority table decides which gesture owns the press.
                const { owner } = claimGesture({
                  // the editor keeps the presses made in it
                  textEdit: () => !!textEdit && !onDrawing,
                  // a uicontrol or a control of the page handles its own press; a right
                  // press, or a left one on a disabled or inactive uicontrol, also runs
                  // its ButtonDownFcn
                  uiControl: () => {
                    const pressed = controlForButtonDown(
                      displayedControls,
                      ((event.clientX - rect.left) * dl.width) / Math.max(1, rect.width),
                      ((event.clientY - rect.top) * dl.height) / Math.max(1, rect.height),
                      event.button
                    );
                    if (pressed) controlButtonDown(pressed, event.button === 2 ? 3 : 1);
                    if (pressed && event.button === 0) {
                      event.preventDefault();
                      event.stopPropagation();
                      return true;
                    }
                    return !!(event.target as Element).closest?.(
                      '[data-control-handle], button, input, select, textarea, [contenteditable="true"]'
                    );
                  },
                  // the overlay of the mode takes the press (it registers its drag)
                  mode: () => {
                    if (tool === 'inspect') return false;
                    quick.down(event);
                    cancel = () => cancelDrag.current?.();
                    return true;
                  },
                  // a press on an annotation moves or resizes it, not the view
                  editHandle: () => {
                    if (!annotationDrag.down(event)) return false;
                    cancel = annotationDrag.cancel;
                    return true;
                  },
                  // a press on the point of a data tip drags the tip along its chart; a
                  // press on its box drags the box to another corner of the point
                  dataTipDrag: () => {
                    quick.down(event);
                    if (event.button !== 0 || !onDrawing) return false;
                    const tip = dataTipAt(dl.rotatableAxes, rect, event.clientX, event.clientY);
                    const boxed = tip
                      ? null
                      : dataTipBoxAt(dl.rotatableAxes, rect, event.clientX, event.clientY);
                    if (!tip && !boxed) return false;
                    event.preventDefault();
                    event.stopPropagation();
                    cancel = tip
                      ? startDataTipDrag(tip, rect, dl, inspector.action)
                      : startDataTipLabelDrag(boxed!, rect, event, inspector.action);
                    return true;
                  },
                  // modeless: click picks, drag pans (2D) or rotates (3D)
                  default: () => {
                    if (!onDrawing) return false;
                    beginModeless(event, (xFrac, yFrac) => {
                      void inspector.action({
                        action: 'pick',
                        x: xFrac * dl.width,
                        y: dl.height - yFrac * dl.height,
                      });
                    });
                    cancel = () => cancelDrag.current?.();
                    return true;
                  },
                });
                interaction.press(owner, event.clientX, event.clientY, cancel);
              }}
            >
              <FigureCanvas
                handle={handle}
                primitives={dl.primitives}
                webglMeshes={dl.webglMeshes}
                surfaceGrids={dl.surfaceGrids}
                axesCameras={dl.axesCameras}
                width={dl.width}
                height={dl.height}
              />
              {dl.rotatableAxes && dl.rotatableAxes.length > 0 && (
                <FigureAxesToolbar
                  axes={dl.rotatableAxes}
                  hovered={quick.axis?.handle ?? null}
                  tool={tool}
                  zoomOut={dl.interactionMode?.direction === 'out'}
                  setTool={setTool}
                  selectAxes={inspector.setAxesHandle}
                  action={(request) => {
                    void figureAction(request);
                  }}
                  buttonClick={(button) => {
                    withFigureSlot(() => rpc('uicontrol.action', { handle: button, value: 1 }))
                      .then(() => refreshRef.current())
                      .catch(() => undefined);
                  }}
                  buttonSelect={(button) => {
                    void withFigureSlot(() =>
                      rpc('uicontrol.action', {
                        handle: button,
                        value: 1,
                        text: '{"selection":true}',
                      })
                    ).catch(() => undefined);
                  }}
                  figureHeight={dl.height}
                  exportFigure={(format) => figureExport.exportFigure(format, 1, false)}
                  saveAs={() => {
                    void saveAs();
                  }}
                  saveAsLabel={figureSaveAsLabel()}
                />
              )}
              {annotationDrag.preview}
              {placing && (
                <FigureAnnotationPlacer
                  item={placing}
                  cancel={() => setPlacing(null)}
                  place={(points) => {
                    const item = placing;
                    setPlacing(null);
                    void insertItem(item, points);
                  }}
                />
              )}
              {textEdit && (
                <FigureTextEditor
                  key={`${textEdit.group}-${textEdit.handle}`}
                  edit={textEdit}
                  cancel={() => setTextEdit(null)}
                  commit={(text) => {
                    const edit = textEdit;
                    setTextEdit(null);
                    void inspector.action({
                      action: 'insert',
                      item: 'text',
                      handle: edit.handle,
                      text,
                      historyGroup: edit.group,
                    });
                  }}
                />
              )}
              {tool === 'inspect' && hoverTip && (
                <HoverTipOverlay
                  tip={hoverTip}
                  figure={dl}
                  axesRect={
                    dl.rotatableAxes?.find((axis) => axis.handle === hoverTip.axesHandle)?.rect
                  }
                />
              )}
              {tool === 'inspect' && (
                <FigureInspection
                  point={inspector.point}
                  objects={inspector.axes?.objects ?? []}
                  width={dl.width}
                  height={dl.height}
                />
              )}
              {rotationBox && (
                <svg
                  className="figure-rotate-box"
                  width={dl.width}
                  height={dl.height}
                  viewBox={`0 0 ${dl.width} ${dl.height}`}
                >
                  {rotationBox.map(([x1, y1, x2, y2], index) => (
                    <line key={index} x1={x1} y1={y1} x2={x2} y2={y2} />
                  ))}
                </svg>
              )}
              {rotationReadout && (
                <div className="figure-rotate-readout" role="status">
                  {tf(
                    'Az: %1, El: %2',
                    Math.round(rotationReadout.azimuth),
                    Math.round(rotationReadout.elevation)
                  )}
                </div>
              )}
              {displayedControls.length > 0 && (
                <FigureControls
                  controls={displayedControls}
                  onAction={controlAction}
                  onMenuSelect={menuSelect}
                  onContextMenuOpen={contextMenuOpen}
                  theme={dl.theme}
                />
              )}
              {dl.is3d && tool === 'rotate' && (
                <div
                  className="figure-panel__rotate"
                  style={{ cursor: ROTATE_CURSOR }}
                  title={t('Drag to rotate')}
                  data-view={dl.view?.join(',')}
                  onMouseDown={startDrag}
                />
              )}
              {tool === 'pan' && (
                <div
                  className="figure-panel__pan"
                  title={t('Drag to pan')}
                  onMouseDown={startPan}
                />
              )}
              {tool === 'zoom' && (
                <div
                  className={
                    dl.interactionMode?.direction === 'out'
                      ? 'figure-panel__zoom figure-panel__zoom--out'
                      : 'figure-panel__zoom'
                  }
                  title={
                    dl.is3d
                      ? t('Click to zoom in, Shift-click to zoom out; scroll to zoom')
                      : t('Drag a box to zoom in; click to zoom in, Shift-click to zoom out')
                  }
                  onMouseDown={(event) =>
                    startFigureZoomRegion(event, {
                      dl,
                      axesHandle: inspector.axes?.handle ?? 0,
                      selectAxes: inspector.setAxesHandle,
                      action: figureAction,
                      cancelDrag,
                    })
                  }
                />
              )}
              {tool === 'edit' && (
                <div
                  className="figure-panel__edit"
                  style={{ cursor: annotationDrag.cursor }}
                  onMouseMove={(event) => {
                    annotationDrag.hover(event);
                    const hit = event.buttons
                      ? null
                      : frameHitAt(dl.selectionFrames, ...figurePixelOf(event, dl));
                    event.currentTarget.style.cursor = hit
                      ? frameGripCursor(hit.grip)
                      : (annotationDrag.cursor ?? '');
                  }}
                  onMouseDown={(event) => {
                    // the right button opens the editing menu (onContextMenu)
                    if (event.button !== 0) return;
                    // a press on a handle of a selected axes, legend, colorbar or text
                    // resizes it, a press inside its frame moves it; inside an axes, the
                    // engine moves what is under the press; Shift selects
                    const found = event.shiftKey
                      ? null
                      : frameHitAt(dl.selectionFrames, ...figurePixelOf(event, dl));
                    const hit =
                      found && found.grip === 'move' && frameHoldsObjects(found.frame)
                        ? null
                        : found;
                    if (hit && hit.grip !== 'move') {
                      startFigureFrameDrag(event, {
                        hit,
                        width: dl.width,
                        height: dl.height,
                        action: figureAction,
                        cancelDrag,
                      });
                      return;
                    }
                    // a press on an annotation moves or resizes it
                    if (annotationDrag.down(event)) return;
                    if (hit) {
                      startFigureFrameDrag(event, {
                        hit,
                        width: dl.width,
                        height: dl.height,
                        action: figureAction,
                        cancelDrag,
                      });
                      return;
                    }
                    startFigureEditSelect(event, {
                      width: dl.width,
                      height: dl.height,
                      action: figureAction,
                      cancelDrag,
                    });
                  }}
                  onDoubleClick={(event) => void figureAction(editOpenRequest(event, dl))}
                />
              )}
              {tool === 'brush' && (
                <div
                  className="figure-panel__brush"
                  title={t('Drag a box or click to brush data; Shift adds or removes points')}
                  onMouseDown={(event) =>
                    startFigureBrushRegion(event, {
                      dl,
                      axesHandle: inspector.axes?.handle ?? 0,
                      selectAxes: inspector.setAxesHandle,
                      action: figureAction,
                      cancelDrag,
                    })
                  }
                />
              )}
              {/* the one layer of the marks of the window, over everything else */}
              <div
                className={FIGURE_OVERLAY_CLASS}
                data-figure-layer="overlay"
                aria-hidden="true"
                data-blocking-input={dl.blockingInput ? 'true' : undefined}
              />
            </div>
          ) : (
            <div className="browser__empty">{t('rendering…')}</div>
          )}
        </div>
        {inspectorOpen && (
          <FigureInspector
            width={preferences.width}
            onWidthChange={(width) => changePreference('width', width)}
            state={inspector.state}
            axes={inspector.axes}
            model={inspectorModel?.model ?? null}
            tree={inspectorModel?.tree ?? null}
            selectedObject={inspectTarget}
            selectObject={(objectHandle) => {
              setSelectedObject(objectHandle);
              // the browsed object also picks the axes that View, Fit and the presets act on
              const axesHandle = axesOfTreeNode(inspectorModel?.tree ?? null, objectHandle);
              if (axesHandle) inspector.setAxesHandle(axesHandle);
            }}
            action={(request) => figureAction(request)}
          />
        )}
      </div>
      {detailsVisible && !toolbarHidden && (
        <>
          {inspector.axes && inspector.axes.objects.length > 0 && (
            <FigureLegend
              objects={inspector.axes.objects}
              action={(request) => {
                void figureAction(request);
              }}
            />
          )}
          <div className="figure-workspace-status">
            <span aria-live="polite">
              {inspector.pending
                ? t('Pending engine update…')
                : figureExport.exporting
                  ? t('Exporting…')
                  : tool === 'rotate'
                    ? t('Rotate · drag to change the view')
                    : tool === 'pan'
                      ? t('Pan · drag to move the view')
                      : tool === 'zoom'
                        ? t('Zoom · drag a box or scroll')
                        : t('Inspect · click a point, drag to pan or rotate')}
            </span>
            <span>
              {inspector.point?.found && inspector.point.position
                ? tf(
                    'Point %1 · %2',
                    inspector.point.index,
                    inspector.point.position
                      .map(
                        (v, i) =>
                          `${inspector.point?.labels?.[i] ?? 'XYZ'[i]} ${Number(v.toPrecision(6))}`
                      )
                      .join(' · ')
                  )
                : inspector.axes
                  ? tf(
                      'Az %1° · El %2°',
                      inspector.axes.View[0].toFixed(1),
                      inspector.axes.View[1].toFixed(1)
                    )
                  : ''}
            </span>
          </div>
        </>
      )}
      {(inspector.error || figureExport.exportError || printError || saveError) && (
        <div className="figure-workspace-error" role="alert">
          {inspector.error || figureExport.exportError || printError || saveError}
        </div>
      )}
      {editMenu.element}
      {figCtx ? (
        <ContextMenuPopup
          items={figCtx.items}
          x={figCtx.x}
          y={figCtx.y}
          onSelect={menuSelect}
          onClose={() => setFigCtx(null)}
        />
      ) : null}
      {tipCtx ? (
        <ContextMenuPopup
          items={dataTipMenuItems(t)}
          x={tipCtx.x}
          y={tipCtx.y}
          onSelect={(item) => void figureAction(dataTipMenuRequest(item, tipCtx.tip))}
          onClose={() => setTipCtx(null)}
        />
      ) : null}
      {modeCtx ? (
        <ContextMenuPopup
          items={modeMenuItems(
            modeCtx.mode,
            (modeCtx.mode === 'pan'
              ? dl?.interactionMode?.panMotion
              : dl?.interactionMode?.zoomMotion) ?? 'both',
            t
          )}
          x={modeCtx.x}
          y={modeCtx.y}
          onSelect={(item) => {
            const request = modeMenuRequest(modeCtx.mode, item, modeCtx.axesHandle, modeCtx.focus);
            if (request) void figureAction(request);
          }}
          onClose={() => setModeCtx(null)}
        />
      ) : null}
      {brushCtx ? (
        <ContextMenuPopup
          items={brushMenuItems(t)}
          x={brushCtx.x}
          y={brushCtx.y}
          onSelect={(item) => {
            const request = brushMenuRequest(item);
            if (!request) return;
            void figureAction(request).then((result) =>
              copyBrushedText(result, navigator.clipboard)
            );
          }}
          onClose={() => setBrushCtx(null)}
        />
      ) : null}
    </div>
  );
}
//=============================================================================
