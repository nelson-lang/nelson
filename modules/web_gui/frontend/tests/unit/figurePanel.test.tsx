//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { act } from 'react';
import { createRoot, type Root } from 'react-dom/client';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
//=============================================================================
type PushHandler = (payload: unknown) => void;
const mocks = vi.hoisted(() => {
  const displayList = {
    width: 640,
    height: 480,
    primitives: [],
    controls: [{ handle: 12, type: 'pushbutton', position: [1, 2, 3, 4] }],
    menus: [{ handle: 21, label: 'File' }],
    contextMenu: [{ handle: 22, label: 'Inspect' }],
    rotatableAxes: [{ handle: 31 }],
    view: [10, 20],
    theme: 'light',
    is3d: false,
  };
  const handlers = new Map<string, PushHandler>();
  return {
    displayList,
    handlers,
    rpc: vi.fn(),
    action: vi.fn(() => Promise.resolve()),
    changePreference: vi.fn(),
    fetchDisplayList: vi.fn(),
    flushWheel: vi.fn(),
    undockFigure: vi.fn(),
    menuSelect: vi.fn(),
    onPopOut: vi.fn(),
    openPrintPreview: vi.fn(),
    webPrompt: vi.fn(),
  };
});
//=============================================================================
vi.mock('../../src/rpc/client', () => ({
  hydrateFigureImages: (value: unknown) => value,
  onPush: (name: string, handler: PushHandler) => {
    mocks.handlers.set(name, handler);
    return () => mocks.handlers.delete(name);
  },
  rpc: mocks.rpc,
}));
vi.mock('../../src/components/PromptHost', () => ({ webPrompt: mocks.webPrompt }));
vi.mock('../../src/panels/FigureCanvas', () => ({
  FigureCanvas: ({
    width,
    height,
    onWebGlBackendChange,
  }: {
    width: number;
    height: number;
    onWebGlBackendChange: (backend: 'software') => void;
  }) => (
    <>
      <canvas data-testid="figure-canvas" width={width} height={height} />
      <button onClick={() => onWebGlBackendChange('software')}>Software fallback</button>
    </>
  ),
}));
vi.mock('../../src/panels/useFigureInspector', () => ({
  useFigureInspector: () => ({
    pending: false,
    error: '',
    axes: { handle: 31, View: [10, 20], objects: [{ handle: 8, label: 'curve' }] },
    state: { canUndo: true, canRedo: false, axes: [{ handle: 31, title: 'Main axes' }] },
    point: null,
    setAxesHandle: vi.fn(),
    action: mocks.action,
    refresh: vi.fn(),
    clearPoint: vi.fn(),
  }),
}));
vi.mock('../../src/panels/useInspectorModel', () => ({ useInspectorModel: () => null }));
vi.mock('../../src/panels/useFigureNavigation', () => ({
  useFigureNavigation: () => ({
    tool: 'inspect',
    setTool: vi.fn(),
    startDrag: vi.fn(),
    startPan: vi.fn(),
    beginModeless: vi.fn(),
    cancelDrag: vi.fn(),
    finishRotation: () => Promise.resolve(true),
  }),
}));
vi.mock('../../src/panels/figureZoomRegion', () => ({ startFigureZoomRegion: vi.fn() }));
vi.mock('../../src/panels/useFigureQuickActions', () => ({
  useFigureQuickActions: () => ({
    key: vi.fn(),
    blur: vi.fn(),
    move: vi.fn(),
    leave: vi.fn(),
    doubleClick: vi.fn(),
    down: vi.fn(),
    axis: null,
  }),
}));
vi.mock('../../src/panels/FigureAxesIndicator', () => ({ FigureAxesIndicator: () => <div /> }));
vi.mock('../../src/panels/useFigureWheelZoom', () => ({
  useFigureWheelZoom: () => mocks.flushWheel,
}));
vi.mock('../../src/panels/useFigurePinch', () => ({ useFigurePinch: vi.fn() }));
vi.mock('../../src/panels/FigureToolbar', () => ({
  FigureToolbar: (props: {
    title: string;
    onAction: (request: Record<string, unknown>) => void;
    detach: () => void;
    print: () => void;
    saveAs: () => void;
    toggleMaximize?: () => void;
    toggleInspector: () => void;
  }) => (
    <div data-testid="toolbar">
      <span>{props.title}</span>
      <button onClick={() => props.onAction({ action: 'fit' })}>Fit</button>
      <button onClick={props.detach}>Detach</button>
      <button onClick={props.toggleInspector}>Inspector</button>
      <button onClick={props.saveAs}>Save as</button>
      <button onClick={props.print}>Print</button>
      {props.toggleMaximize ? <button onClick={props.toggleMaximize}>Maximize</button> : null}
    </div>
  ),
}));
vi.mock('../../src/panels/figureShortcuts', () => ({ isFigureFormTarget: () => false }));
vi.mock('../../src/panels/FigureInspector', () => ({
  FigureInspector: () => <aside data-testid="inspector" />,
}));
vi.mock('../../src/panels/figureTree', () => ({ axesOfTreeNode: () => 31 }));
vi.mock('../../src/panels/FigureInspection', () => ({ FigureInspection: () => <div /> }));
vi.mock('../../src/panels/FigureLegend', () => ({
  FigureLegend: () => <div data-testid="legend" />,
}));
vi.mock('../../src/panels/figurePreferences', () => ({
  useFigurePreferences: () => ({
    preferences: { properties: true, details: true, width: 300 },
    change: mocks.changePreference,
  }),
}));
vi.mock('../../src/panels/useFigureExport', () => ({
  useFigureExport: () => ({ exporting: false, exportError: '', exportFigure: vi.fn() }),
}));
vi.mock('../../src/panels/FigureControls', () => ({
  FigureControls: ({
    onAction,
  }: {
    onAction: (control: { handle: number }, value: number, text: string) => void;
  }) => <button onClick={() => onAction({ handle: 12 }, 1, 'go')}>Control</button>,
}));
vi.mock('../../src/panels/uihtmlHost', () => ({
  installUiHtmlMessageBridge: vi.fn(),
  releaseUiHtmlHosts: vi.fn(),
  retainUiHtmlHosts: vi.fn(),
  syncUiHtmlHosts: vi.fn(),
}));
vi.mock('../../src/panels/FigureMenuBar', () => ({
  FigureMenuBar: ({ onSelect }: { onSelect: (handle: number) => void }) => (
    <button onClick={() => onSelect(21)}>Menu</button>
  ),
  ContextMenuPopup: ({
    onSelect,
    onClose,
  }: {
    onSelect: (handle: number) => void;
    onClose: () => void;
  }) => (
    <div data-testid="context-menu">
      <button onClick={() => onSelect(22)}>Context action</button>
      <button onClick={onClose}>Close context</button>
    </div>
  ),
}));
vi.mock('../../src/panels/figureControlLayout', () => ({
  figureWindowNeedsResize: () => false,
  positionFigureControl: (control: unknown) => control,
}));
vi.mock('../../src/desktop/figureQueue', () => ({
  createResponseOrder: () => (callback: (value: unknown) => unknown) => callback,
  fetchDisplayList: mocks.fetchDisplayList,
  withFigureSlot: (callback: () => Promise<unknown>) => callback(),
}));
vi.mock('../../src/desktop/figureDetach', () => ({
  startDetachedHeartbeat: vi.fn(() => () => undefined),
}));
vi.mock('../../src/desktop/desktop', () => ({ undockFigure: mocks.undockFigure }));
vi.mock('../../src/panels/figureWebGlGeometry', () => ({
  hasCompleteFigureWebGlGeometry: () => true,
  isMatrixOnlyWebGlFrame: () => false,
  queueFigureWebGlAnimationFrameForHandle: vi.fn(),
  retainFigureDisplayListWebGlGeometry: (value: unknown) => value,
}));
vi.mock('../../src/panels/useFigureMouse', () => ({ useFigureMouse: () => ({}) }));
vi.mock('../../src/panels/figureAnimationFrameQueue', () => ({
  createLatestAnimationFrameQueue: () => ({ push: vi.fn(), cancel: vi.fn() }),
}));
vi.mock('../../src/panels/figureDisplayListReuse', () => ({
  reuseStableDisplayListParts: (_previous: unknown, next: unknown) => next,
}));
vi.mock('../../src/panels/figureInitialSnapshot', () => ({
  loadInitialFigureSnapshot: vi.fn(async (_fetch: unknown, accept: (value: unknown) => void) => {
    accept(mocks.displayList);
  }),
}));
vi.mock('../../src/panels/figurePrint', () => ({ openFigurePrintPreview: mocks.openPrintPreview }));
vi.mock('../../src/i18n', () => ({
  t: (text: string) => text,
  tf: (text: string, ...values: unknown[]) =>
    values.reduce((current, value, index) => current.replace(`%${index + 1}`, String(value)), text),
}));
import { FigurePanel } from '../../src/panels/FigurePanel';
//=============================================================================
let root: Root;
let host: HTMLDivElement;
async function flush(): Promise<void> {
  for (let i = 0; i < 8; i += 1) {
    await act(async () => {
      await Promise.resolve();
    });
  }
}
async function renderFigure(): Promise<void> {
  await act(async () => root.render(<FigurePanel handle={7} title="Figure 8" />));
  await act(async () => {
    await vi.advanceTimersByTimeAsync(250);
  });
  await flush();
}
function click(label: string): void {
  const button = Array.from(host.querySelectorAll('button')).find(
    (item) => item.textContent === label
  );
  expect(button).toBeTruthy();
  act(() => button!.dispatchEvent(new MouseEvent('click', { bubbles: true })));
}
//=============================================================================
beforeEach(() => {
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  vi.useFakeTimers();
  mocks.handlers.clear();
  delete (mocks.displayList as { webglMeshes?: unknown[] }).webglMeshes;
  mocks.fetchDisplayList.mockResolvedValue(mocks.displayList);
  mocks.webPrompt.mockResolvedValue('/tmp/figure.png');
  mocks.openPrintPreview.mockImplementation(async (produce: () => Promise<Blob>) => {
    await produce();
  });
  mocks.rpc.mockResolvedValue({});
  host = document.createElement('div');
  document.body.appendChild(host);
  root = createRoot(host);
});
//=============================================================================
afterEach(() => {
  act(() => root.unmount());
  host.remove();
  vi.useRealTimers();
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});
//=============================================================================
describe('FigurePanel', () => {
  it('loads a figure, reacts to title pushes, and routes toolbar and menu actions', async () => {
    await renderFigure();

    expect(host.querySelector('[data-testid="figure-canvas"]')).toBeTruthy();
    expect(host.querySelector('[data-testid="inspector"]')).toBeTruthy();
    expect(host.querySelector('[data-testid="legend"]')).toBeTruthy();

    act(() => mocks.handlers.get('figure.title')?.({ handle: 7, title: 'Updated Figure' }));
    expect(host.querySelector('[data-testid="toolbar"]')?.textContent).toContain('Updated Figure');

    click('Fit');
    await flush();
    expect(mocks.flushWheel).toHaveBeenCalledOnce();
    expect(mocks.action).toHaveBeenCalledWith(expect.objectContaining({ action: 'fit' }));

    click('Menu');
    click('Control');
    expect(mocks.rpc).toHaveBeenCalledWith('uicontrol.action', { handle: 21, value: 0, text: '' });
    expect(mocks.rpc).toHaveBeenCalledWith('uicontrol.action', {
      handle: 12,
      value: 1,
      text: 'go',
    });
  });

  it('opens the figure context menu and detaches a docked figure', async () => {
    await renderFigure();

    const canvasBox = host.querySelector('.figure-panel__canvas')!;
    act(() => {
      canvasBox.dispatchEvent(
        new MouseEvent('contextmenu', { bubbles: true, cancelable: true, clientX: 32, clientY: 48 })
      );
    });
    expect(host.querySelector('[data-testid="context-menu"]')).toBeTruthy();
    click('Context action');
    expect(mocks.rpc).toHaveBeenCalledWith('uicontrol.action', { handle: 22, value: 0, text: '' });

    click('Detach');
    expect(mocks.undockFigure).toHaveBeenCalledWith(7, 'Figure 8');
  });

  it('saves, prints, maximizes and fetches the software fallback when requested', async () => {
    (mocks.displayList as { webglMeshes?: unknown[] }).webglMeshes = [{}];
    mocks.rpc.mockImplementation((method: string) => {
      if (method === 'figure.action')
        return Promise.resolve({ bytes: [60, 115, 118, 103, 47, 62] });
      return Promise.resolve({});
    });
    let maximized = false;
    const panelApi = {
      exitMaximized: vi.fn(() => {
        maximized = false;
      }),
      isMaximized: () => maximized,
      maximize: vi.fn(() => {
        maximized = true;
      }),
    };
    await act(async () =>
      root.render(<FigurePanel handle={7} title="Figure 8" panelApi={panelApi} />)
    );
    await act(async () => {
      await vi.advanceTimersByTimeAsync(250);
    });
    await flush();

    click('Save as');
    await flush();
    click('Print');
    await flush();
    click('Maximize');
    click('Maximize');
    click('Software fallback');
    await flush();

    expect(mocks.rpc).toHaveBeenCalledWith('figure.saveAs', { handle: 7, path: '/tmp/figure.png' });
    expect(mocks.openPrintPreview).toHaveBeenCalledOnce();
    expect(panelApi.maximize).toHaveBeenCalledOnce();
    expect(panelApi.exitMaximized).toHaveBeenCalledOnce();
    expect(mocks.fetchDisplayList).toHaveBeenCalledWith({ handle: 7, softwareFallback: true });
  });

  it('refreshes after updates and a missing payload while ignoring a different figure', async () => {
    await renderFigure();
    const initialFetches = mocks.fetchDisplayList.mock.calls.length;
    act(() => mocks.handlers.get('figure.updated')?.({ handle: 99 }));
    act(() => mocks.handlers.get('figure.payloadMissing')?.({ handle: 99 }));
    expect(mocks.fetchDisplayList).toHaveBeenCalledTimes(initialFetches);

    act(() => mocks.handlers.get('figure.updated')?.({ handle: 7 }));
    act(() => mocks.handlers.get('figure.payloadMissing')?.({ handle: 7 }));
    act(() => mocks.handlers.get('figure.payloadMissing')?.({ handle: 7 }));
    act(() =>
      mocks.handlers.get('figure.frame')?.({
        displayList: { ...mocks.displayList, handle: 7, matrixOnly: true },
        handle: 7,
      })
    );
    await flush();
    expect(mocks.fetchDisplayList.mock.calls.length).toBeGreaterThan(initialFetches);
  });
});
//=============================================================================
