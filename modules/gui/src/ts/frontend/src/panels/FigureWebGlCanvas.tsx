//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useEffect, useMemo, useRef, useState } from 'react';
import type { FigureSurfaceGrid, FigureWebGlMesh } from '../rpc/types';
import {
  createFigureWebGlRenderer,
  resolveRequestedBackend,
  type FigureWebGlBackend,
  type FigureWebGlRenderer,
} from './figureWebGlRenderer';
import {
  hasCompleteFigureWebGlGeometry,
  queueLatestWebGlAnimationFrame,
  retainFigureWebGlGeometry,
  takePendingFigureWebGlAnimationFrame,
  type FigureWebGlGeometry,
} from './figureWebGlGeometry';
import { recordFigureCanvasMeasurement } from './figureCanvasProfile';
import { retainFigureSurfaceGrids, type FigureSurfaceResources } from './figureSurfaceGrids';
import type { MarkerSpriteBatch } from './figureMarkerSprites';
import { t } from '../i18n';
//=============================================================================
// What draws the scene: WebGL 2, not known yet, or nothing when it cannot be created.
export type FigureSceneBackend = FigureWebGlBackend | 'pending' | 'unavailable';
//=============================================================================
export function shouldRetryWebGlPresentation(
  userAgent = window.navigator.userAgent,
  vendor = window.navigator.vendor
): boolean {
  const ua = userAgent.toLowerCase();
  const isFirefox = ua.includes('firefox') || ua.includes('fxios');
  if (isFirefox) return true;
  const isChromium =
    ua.includes('chrome') || ua.includes('chromium') || ua.includes('crios') || ua.includes('edg/');
  const isSafari = ua.includes('safari') && !isChromium;
  return isSafari || vendor.toLowerCase().includes('apple computer');
}
//=============================================================================
export function FigureWebGlCanvas({
  handle,
  meshes,
  grids = [],
  markers = [],
  width,
  height,
  onBackendChange,
}: {
  handle: number;
  meshes: FigureWebGlMesh[];
  grids?: FigureSurfaceGrid[];
  // Markers of 3-D axes, drawn in the depth buffer of the meshes and grids.
  markers?: MarkerSpriteBatch[];
  width: number;
  height: number;
  onBackendChange?: (backend: FigureWebGlBackend | 'unavailable') => void;
}): JSX.Element {
  const canvasRef = useRef<HTMLCanvasElement>(null);
  const rendererRef = useRef<FigureWebGlRenderer | null>(null);
  const geometryRef = useRef(new Map<number, FigureWebGlGeometry>());
  const animationQueueRef = useRef<FigureWebGlMesh[][]>([]);
  const animationFrameRef = useRef<number | null>(null);
  const presentationFrameRef = useRef<number | null>(null);
  const renderSerialRef = useRef(0);
  const webGlFailedRef = useRef(false);
  const hasRenderedFrameRef = useRef(false);
  const [backend, setBackend] = useState<FigureSceneBackend>('pending');
  const requestedBackend = resolveRequestedBackend();
  // Keep the callback in a ref so the renderer effect never re-runs (and never
  // tears down the WebGL context) because a parent passed a fresh closure.
  const onBackendChangeRef = useRef(onBackendChange);
  onBackendChangeRef.current = onBackendChange;
  // Grid arrays are decoded once and kept; a matrix-only mesh frame reuses the last grids.
  const gridResourcesRef = useRef<FigureSurfaceResources>(new Map());
  const retainedGrids = useMemo(
    () => retainFigureSurfaceGrids(grids, gridResourcesRef.current),
    [grids]
  );
  const gridsRef = useRef(retainedGrids);
  gridsRef.current = retainedGrids;
  const markersRef = useRef(markers);
  markersRef.current = markers;
  const retainedMeshes = useMemo(
    () => retainFigureWebGlGeometry(meshes, geometryRef.current),
    [meshes]
  );

  useEffect(() => {
    const canvas = canvasRef.current;
    if (!canvas) return;
    let cancelled = false;
    createFigureWebGlRenderer(canvas, requestedBackend)
      .then((renderer) => {
        if (cancelled) {
          renderer?.destroy();
          return;
        }
        rendererRef.current = renderer;
        webGlFailedRef.current = renderer === null;
        hasRenderedFrameRef.current = false;
        const nextBackend = renderer?.backend ?? 'unavailable';
        setBackend(nextBackend);
        onBackendChangeRef.current?.(nextBackend);
      })
      .catch(() => {
        if (!cancelled) {
          webGlFailedRef.current = true;
          hasRenderedFrameRef.current = false;
          setBackend('unavailable');
          onBackendChangeRef.current?.('unavailable');
        }
      });
    return () => {
      cancelled = true;
      rendererRef.current?.destroy();
      rendererRef.current = null;
      hasRenderedFrameRef.current = false;
      if (presentationFrameRef.current !== null) {
        window.cancelAnimationFrame(presentationFrameRef.current);
        presentationFrameRef.current = null;
      }
    };
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, []);

  // A renderer that throws is dropped: the message below takes its place.
  const failWebGl = (): void => {
    webGlFailedRef.current = true;
    rendererRef.current?.destroy();
    rendererRef.current = null;
    hasRenderedFrameRef.current = false;
    setBackend('unavailable');
    onBackendChangeRef.current?.('unavailable');
  };

  const schedulePresentationRetry = (
    frame: FigureWebGlMesh[],
    frameWidth: number,
    frameHeight: number,
    serial: number
  ): void => {
    if (presentationFrameRef.current !== null) {
      window.cancelAnimationFrame(presentationFrameRef.current);
    }
    presentationFrameRef.current = window.requestAnimationFrame(() => {
      presentationFrameRef.current = null;
      if (renderSerialRef.current !== serial) return;
      const renderer = rendererRef.current;
      if (!renderer || webGlFailedRef.current) return;
      try {
        const started = performance.now();
        renderer.render(
          frame,
          frameWidth,
          frameHeight,
          window.devicePixelRatio || 1,
          true,
          gridsRef.current,
          markersRef.current
        );
        recordFigureCanvasMeasurement(
          'webGlRenderCalls',
          'webGlRenderMs',
          performance.now() - started
        );
      } catch {
        failWebGl();
      }
    });
  };

  const renderWebGlFrame = (
    frame: FigureWebGlMesh[],
    frameWidth: number,
    frameHeight: number
  ): 'rendered' | 'pending' | 'skipped' | 'failed' => {
    if (!hasCompleteFigureWebGlGeometry(frame)) return 'skipped';
    const renderer = rendererRef.current;
    if (!renderer) return webGlFailedRef.current ? 'failed' : 'pending';
    try {
      const started = performance.now();
      const firstFrame = !hasRenderedFrameRef.current;
      const serial = ++renderSerialRef.current;
      renderer.render(
        frame,
        frameWidth,
        frameHeight,
        window.devicePixelRatio || 1,
        firstFrame,
        gridsRef.current,
        markersRef.current
      );
      recordFigureCanvasMeasurement(
        'webGlRenderCalls',
        'webGlRenderMs',
        performance.now() - started
      );
      if (!hasRenderedFrameRef.current) {
        hasRenderedFrameRef.current = true;
        if (shouldRetryWebGlPresentation()) {
          schedulePresentationRetry(frame, frameWidth, frameHeight, serial);
        }
      }
      return 'rendered';
    } catch {
      failWebGl();
      return 'failed';
    }
  };

  useEffect(() => {
    const eventName = `nelson:figure-webgl-frame:${handle}`;
    const renderNext = () => {
      animationFrameRef.current = null;
      const next = animationQueueRef.current.shift();
      if (next) {
        if (renderWebGlFrame(next, width, height) === 'pending') {
          // Renderer not created yet: hold the frame, the backend effect
          // renders the retained meshes when the renderer resolves. Do not
          // reschedule here, that would spin a rAF loop until resolution.
          animationQueueRef.current = queueLatestWebGlAnimationFrame(
            animationQueueRef.current,
            next
          );
          return;
        }
      }
      if (animationQueueRef.current.length > 0) {
        animationFrameRef.current = window.requestAnimationFrame(renderNext);
      }
    };
    const receive = (event: Event) => {
      const meshes = (event as CustomEvent<FigureWebGlMesh[]>).detail;
      const retained = retainFigureWebGlGeometry(meshes, geometryRef.current);
      if (!hasCompleteFigureWebGlGeometry(retained)) return;
      animationQueueRef.current = queueLatestWebGlAnimationFrame(
        animationQueueRef.current,
        retained
      );
      if (animationFrameRef.current !== null) return;
      animationFrameRef.current = window.requestAnimationFrame(renderNext);
    };
    window.addEventListener(eventName, receive);
    const pending = takePendingFigureWebGlAnimationFrame(handle);
    if (pending) {
      receive(new CustomEvent(eventName, { detail: pending }));
    }
    return () => {
      window.removeEventListener(eventName, receive);
      if (animationFrameRef.current !== null) {
        window.cancelAnimationFrame(animationFrameRef.current);
        animationFrameRef.current = null;
      }
      animationQueueRef.current = [];
    };
  }, [handle, height, width]);

  useEffect(() => {
    if (backend === 'pending' || backend === 'unavailable') return;
    const frame = window.requestAnimationFrame(() => {
      // A frame parked while the renderer was still resolving supersedes the
      // props: it is the most recent animation state for this figure.
      const parked = animationQueueRef.current.shift();
      renderWebGlFrame(parked ?? retainedMeshes, width, height);
    });
    return () => window.cancelAnimationFrame(frame);
  }, [backend, retainedGrids, markers, height, retainedMeshes, width]);

  const layerStyle = {
    position: 'absolute' as const,
    left: 0,
    top: 0,
    width,
    height,
    pointerEvents: 'none' as const,
  };
  return (
    <>
      <canvas
        ref={canvasRef}
        data-figure-renderer={backend}
        style={{ ...layerStyle, display: backend === 'unavailable' ? 'none' : 'block' }}
      />
      {backend === 'unavailable' && (
        <div
          role="status"
          data-figure-message="webgl-unavailable"
          style={{
            ...layerStyle,
            display: 'flex',
            alignItems: 'center',
            justifyContent: 'center',
          }}
        >
          <span
            style={{
              maxWidth: '80%',
              padding: '6px 10px',
              borderRadius: 4,
              background: 'rgba(255, 255, 255, 0.9)',
              color: '#333',
              font: '13px sans-serif',
              textAlign: 'center',
            }}
          >
            {t('This figure needs WebGL 2, which is not available here.')}
          </span>
        </div>
      )}
    </>
  );
}
//=============================================================================
