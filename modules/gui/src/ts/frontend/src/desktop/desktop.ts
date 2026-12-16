//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { DockviewApi, IDockviewPanel } from 'dockview';
import { normalizePathKey } from '../editor/debugDecorations';
import { clearDetached, markDetached } from './figureDetach';
import { addRecentFile } from './recentFiles';
import { selectVariable } from './variableHost';
import { getDesktopCapabilities } from './capabilities';
import { isMobileViewport } from './layout';
import { corePanelTitle } from './panelTitles';
import { isWasmRuntime } from './platform';
import {
  getHelpLangSync,
  refreshHelpLang,
  resolveHelpTarget,
  resolveHelpTargetSync,
  type HelpTarget,
} from './helpIndex';
import { navigateHelpWindowIfOpen, showHelpInWindow } from './helpWindow';
import { tf } from '../i18n';
import { onPush, rpc } from '../rpc/client';
import { OPEN_PREFS_EVENT } from '../components/PreferencesHost';
//=============================================================================
export const FIGURE_CLOSED_EVENT = 'nelson-gui.figure-closed';
let api: DockviewApi | null = null;
let shellSeq = 0;
let dockActivationSerial = 0;
const listeners = new Set<() => void>();
const subscriptions: { dispose(): void }[] = [];
type OpenPanelOptions = {
  focus?: boolean;
};
//=============================================================================
function notify(): void {
  listeners.forEach((listener) => listener());
}
//=============================================================================
export function subscribeDock(listener: () => void): () => void {
  listeners.add(listener);
  return () => listeners.delete(listener);
}
//=============================================================================
export function getDockActivationSerial(): number {
  return dockActivationSerial;
}
//=============================================================================
// a debugger stop opens the paused file in the editor, once per stop (the revision changes)
let lastDebugStopRevision = -1;
let debugStopSubscribed = false;
export function watchDebuggerStops(): void {
  if (debugStopSubscribed) return;
  debugStopSubscribed = true;
  onPush('debugger.state', (payload) => {
    const state = payload as {
      paused?: boolean;
      currentFile?: string | null;
      currentLine?: number | null;
      revision?: number;
    };
    if (!state?.paused || !state.currentFile || !state.currentLine) return;
    const revision = typeof state.revision === 'number' ? state.revision : -1;
    if (revision === lastDebugStopRevision) return;
    lastDebugStopRevision = revision;
    // Surface the Call Stack on every pause so the debugger GUI shows where we are
    // (and brings the tab to the front even when it was a background tab); the editor
    // is opened LAST so it keeps keyboard focus for stepping.
    ensureCorePanel('callstack');
    openEditor(state.currentFile, state.currentLine);
  });
}
//=============================================================================
// Engine desktop functions (preferences, workspace, commandhistory, filebrowser,
// openvar) ask the desktop to open or focus a panel.
let desktopCommandsSubscribed = false;
export function watchDesktopCommands(): void {
  if (desktopCommandsSubscribed) return;
  desktopCommandsSubscribed = true;
  onPush('desktop.showPreferences', () => {
    window.dispatchEvent(new Event(OPEN_PREFS_EVENT));
  });
  onPush('desktop.showPanel', (payload) => {
    const panel = (payload as { panel?: string })?.panel;
    if (panel) {
      ensureCorePanel(panel as Parameters<typeof ensureCorePanel>[0]);
    }
  });
  onPush('desktop.openVariable', (payload) => {
    const name = (payload as { name?: string })?.name;
    if (name) {
      openVariable(name);
    }
  });
}
//=============================================================================
export function setDockApi(next: DockviewApi): void {
  subscriptions.splice(0).forEach((subscription) => subscription.dispose());
  api = next;
  subscriptions.push(
    next.onDidActivePanelChange(() => {
      dockActivationSerial += 1;
      notify();
    }),
    next.onDidAddPanel(notify),
    next.onDidRemovePanel(notify),
    next.onDidMovePanel(notify)
  );
  notify();
}
//=============================================================================
export function getDockApi(): DockviewApi | null {
  return api;
}
//=============================================================================
function focusPanel(panel: IDockviewPanel): void {
  // A panel can already be the selected tab of an inactive group. Activate the
  // group explicitly first: relying on the panel's selected-tab state alone
  // leaves Dockview's global activePanel pointing at the previous group under
  // concurrent layout work.
  panel.group.api.setActive();
  panel.api.setActive();
  panel.focus();
  // Dockview may consider a just-added tab active before emitting its active
  // change event. Notify the shell explicitly so rail state never lags behind.
  notify();
}
//=============================================================================
function focusPanelWhenReady(panel: IDockviewPanel): void {
  focusPanel(panel);
  // addPanel can return before Dockview has committed the new group/tab to
  // the DOM. A second activation on the next frame closes that race without
  // polling or stealing focus from a later user action.
  window.requestAnimationFrame(() => {
    if (api?.getPanel(panel.id) === panel) focusPanel(panel);
  });
}
//=============================================================================
function focusOrAdd(
  id: string,
  component: string,
  title: string,
  params: Record<string, unknown>,
  position?: Parameters<DockviewApi['addPanel']>[0]['position'],
  options: OpenPanelOptions = {}
): void {
  if (!api) return;
  const shouldFocus = options.focus ?? true;
  const existing = api.getPanel(id);
  if (existing) {
    if (shouldFocus) focusPanel(existing);
    return;
  }
  const previousActive = shouldFocus ? null : api.activePanel;
  const panel = api.addPanel({ id, component, title, params, position });
  if (shouldFocus) {
    focusPanelWhenReady(panel);
  } else if (previousActive && api.getPanel(previousActive.id) === previousActive) {
    focusPanel(previousActive);
  } else {
    notify();
  }
}
//=============================================================================
export function openVariable(name: string): void {
  selectVariable(name);
  ensureCorePanel('variables');
}
//=============================================================================
export function openFigure(handle: number, title: string, options: OpenPanelOptions = {}): void {
  const position =
    isWasmRuntime() && api?.getPanel('console')
      ? ({ referencePanel: 'console', direction: 'within' } as const)
      : undefined;
  focusOrAdd(`fig:${handle}`, 'figure', title, { handle, title }, position, options);
}
//=============================================================================
export function popOutFigure(handle: number, title: string): void {
  const url = new URL(window.location.href);
  url.searchParams.set('figure', String(handle));
  const win = window.open(
    `${url.pathname}${url.search}`,
    `nelson-figure-${handle}`,
    'width=840,height=680,menubar=no,toolbar=no'
  );
  if (!win) return;
  markDetached(handle, title);
  const watch = window.setInterval(() => {
    if (!win.closed) return;
    window.clearInterval(watch);
    clearDetached(handle);
    openFigure(handle, title);
  }, 300);
  closeFigurePanel(handle);
}
//=============================================================================
export function closeFigurePanel(handle: number): void {
  const panel = api?.getPanel(`fig:${handle}`);
  if (panel && api) api.removePanel(panel);
}
//=============================================================================
export function updateFigurePanelTitle(handle: number, title: string): void {
  const panel = api?.getPanel(`fig:${handle}`);
  if (panel) {
    if (panel.title !== title) panel.api.setTitle(title);
    if (panel.params?.title !== title) panel.api.updateParameters({ title });
  }
}
//=============================================================================
// Figures that currently live in their own native window (undocked). The
// desktop must not re-dock these during figure.list reconciliation.
const figuresInWindow = new Set<number>();
export function isFigureInWindow(handle: number): boolean {
  return figuresInWindow.has(handle);
}
//=============================================================================
export function markFigureInWindow(handle: number): void {
  figuresInWindow.add(handle);
}
//=============================================================================
export function unmarkFigureInWindow(handle: number): void {
  figuresInWindow.delete(handle);
}
//=============================================================================
// Open (or focus) a figure in a separate native window. No transient docked panel
// is opened while it launches, so the figure never flashes inside the desktop. If
// the backend cannot open the window it pushes figure.window {open:false} and the
// rpc failure path below re-docks it.
export function openFigureInSeparateWindow(handle: number, title: string): void {
  markFigureInWindow(handle);
  closeFigurePanel(handle);
  void rpc('figure.undock', { handle }).catch(() => {
    unmarkFigureInWindow(handle);
    openFigure(handle, title);
  });
}
//=============================================================================
// The backend confirms the native window close via figure.window.
export function dockFigureFromWindow(handle: number, title: string): void {
  unmarkFigureInWindow(handle);
  openFigure(handle, title);
  void rpc('figure.dock', { handle }).catch(() => undefined);
}
//=============================================================================
// In the packaged desktop the figure becomes a native window; elsewhere
// a browser popup, since a page cannot open a native OS window.
export function undockFigure(handle: number, title: string): void {
  if (getDesktopCapabilities().launchMode === 'webview') {
    openFigureInSeparateWindow(handle, title);
  } else {
    popOutFigure(handle, title);
  }
}
//=============================================================================
export async function closeDesktopPanel(panel: IDockviewPanel): Promise<void> {
  if (!panel.id.startsWith('fig:')) {
    panel.api.close();
    return;
  }
  const handle = Number(panel.id.slice(4));
  if (!Number.isFinite(handle)) {
    panel.api.close();
    return;
  }
  try {
    await rpc('figure.close', { handle });
  } catch {
    // The engine may already have closed the figure through a command. The tab
    // is stale in that case and should still disappear.
  }
  window.dispatchEvent(new CustomEvent(FIGURE_CLOSED_EVENT, { detail: { handle } }));
  if (api?.getPanel(panel.id) === panel) panel.api.close();
}
//=============================================================================
// Documents (editors, notebooks) stack as tabs in the console group (center),
// next to the Command Window, not the active group (e.g. the Files sidebar,
// which would cover the file list). An open document of the same kind wins.
function documentPosition(
  prefix: string
): Parameters<DockviewApi['addPanel']>[0]['position'] | undefined {
  if (!api) return undefined;
  const existing = api.panels.find((p) => p.id.startsWith(prefix));
  if (existing) return { referencePanel: existing.id, direction: 'within' };
  return api.getPanel('console') ? { referencePanel: 'console', direction: 'within' } : undefined;
}
//=============================================================================
// One tab per Notebook file: a .nlx focuses its existing tab or adds one titled
// by file name. No path opens a fresh untitled document.
let notebookSeq = 0;
export function openNotebook(path?: string): void {
  if (!api) return;
  const position = documentPosition('notebook:');
  if (path) {
    const base = path.split(/[\\/]/).pop() ?? path;
    addRecentFile(path);
    focusOrAdd(`notebook:${path}`, 'notebook', base || 'document.nlx', { path }, position);
  } else {
    notebookSeq += 1;
    focusOrAdd(
      `notebook:untitled:${notebookSeq}`,
      'notebook',
      `Notebook ${notebookSeq}`,
      {},
      position
    );
  }
}
//=============================================================================
export function openEditor(path: string, line?: number, column?: number): void {
  // A Notebook document goes to the Notebook editor, not the plain text editor.
  if (/\.nlx$/i.test(path)) {
    openNotebook(path);
    return;
  }
  const base = path.split(/[\\/]/).pop() ?? path;
  if (path) addRecentFile(path);
  // the id follows one spelling of the path: a stop must find the tab the user opened
  focusOrAdd(
    `editor:${normalizePathKey(path)}`,
    'editor',
    base || 'untitled.m',
    { path, line, column },
    documentPosition('editor:')
  );
  if (line && line > 0) {
    setTimeout(
      () =>
        window.dispatchEvent(
          new CustomEvent('nelson-gui.editor-goto', { detail: { path, line, column } })
        ),
      0
    );
  }
}
//=============================================================================
// A `handle` binds the panel to a scriptable `terminal` object (its id is
// `terminal:<handle>`, so later pushes and close find it); without one the panel
// is an anonymous "New Terminal" the user typed into. WindowStyle 'normal' opens
// it as a floating window instead of a docked panel.
export function openShell(
  handle?: number,
  opts?: { name?: string; theme?: string; windowStyle?: string }
): void {
  if (!api) return;
  if (typeof handle === 'number' && Number.isFinite(handle)) {
    const id = `terminal:${handle}`;
    const existing = api.getPanel(id);
    if (existing) {
      focusPanel(existing);
      return;
    }
    const title = opts?.name && opts.name.length > 0 ? opts.name : tf('Terminal %1', handle);
    const panel = api.addPanel({
      id,
      component: 'shell',
      title,
      params: { handle, theme: opts?.theme },
    });
    if (opts?.windowStyle === 'normal') {
      // Dockview commits the new group asynchronously, so float on the next tick.
      setTimeout(() => {
        const p = api?.getPanel(id);
        if (p && p.api.location.type !== 'floating') {
          api?.addFloatingGroup(p, { x: 80, y: 80, width: 720, height: 480 });
        }
      }, 0);
    }
    focusPanel(panel);
    return;
  }
  const id = `shell:${++shellSeq}`;
  const panel = api.addPanel({ id, component: 'shell', title: tf('Terminal %1', shellSeq) });
  focusPanel(panel);
}
//=============================================================================
export function closeShell(handle: number): void {
  api?.getPanel(`terminal:${handle}`)?.api.close();
}
//=============================================================================
export function focusShell(handle: number): void {
  if (!api) return;
  const panel = api.getPanel(`terminal:${handle}`);
  if (panel) focusPanel(panel);
}
//=============================================================================
const CORE_PANEL_COMPONENTS: Record<string, string> = {
  console: 'console',
  files: 'files',
  workspace: 'workspace',
  history: 'history',
  newsfeed: 'newsfeed',
  variables: 'variables',
  help: 'help',
  assistant: 'assistant',
  examples: 'examples',
  notebook: 'notebook',
  packages: 'packages',
  profiler: 'profiler',
  diagnostics: 'diagnostics',
  terminal: 'shell',
  breakpoints: 'breakpoints',
  callstack: 'callstack',
};
//=============================================================================
function corePosition(id: string): Parameters<DockviewApi['addPanel']>[0]['position'] | undefined {
  if (!api) return undefined;
  if (isMobileViewport()) {
    // Mobile: every panel joins the single full-width group as a tab instead
    // of docking beside the others (which would squeeze them off-screen).
    const ref = api.getPanel('console') ?? api.panels.find((p) => p.id !== id);
    if (ref && ref.id !== id) return { referencePanel: ref.id, direction: 'within' };
    return undefined;
  }
  if (id === 'files') {
    if (api.getPanel('workspace')) return { referencePanel: 'workspace', direction: 'above' };
    if (api.getPanel('console')) return { referencePanel: 'console', direction: 'left' };
  }
  if (id === 'workspace') {
    if (api.getPanel('files')) return { referencePanel: 'files', direction: 'below' };
    if (api.getPanel('console')) return { referencePanel: 'console', direction: 'left' };
  }
  if (
    [
      'history',
      'variables',
      'profiler',
      'newsfeed',
      'diagnostics',
      'terminal',
      'breakpoints',
      'callstack',
    ].includes(id)
  ) {
    if (!api.getPanel('workspace')) ensureCorePanel('workspace');
    return api.getPanel('workspace')
      ? { referencePanel: 'workspace', direction: 'within' }
      : undefined;
  }
  if (id === 'console' && api.getPanel('files')) {
    return { referencePanel: 'files', direction: 'right' };
  }
  if (['help', 'examples', 'packages', 'notebook'].includes(id) && api.getPanel('console')) {
    return { referencePanel: 'console', direction: 'within' };
  }
  return undefined;
}
//=============================================================================
// Documentation opens in the dedicated "nelson-help" window. From a user gesture
// (toolbar, menu, help-on-selection) the window opens/raises; a `doc` typed in
// the terminal has no gesture, so if the window is not already open the popup is
// blocked and we fall back to the docked Documentation panel — help is never lost.
export function openHelp(topic?: string, target?: { open?: string; search?: string }): void {
  const name = (topic || '').trim();
  // Installed-toolbox pages live only in the engine filesystem, not in the
  // service-worker viewer, so they can only render in the docked panel.
  if (!target && name.includes('.')) {
    openHelpInPanel(topic, target);
    return;
  }
  const lang = getHelpLangSync();
  const resolved: HelpTarget | null = target ?? (name ? resolveHelpTargetSync(name) : {});
  const win = showHelpInWindow(resolved ?? {}, lang);
  if (!win) {
    openHelpInPanel(topic, target);
    return;
  }
  if (resolved === null) {
    // The index was not primed yet: refine to the exact page once it loads.
    void resolveHelpTarget(name).then((refined) => navigateHelpWindowIfOpen(refined, lang));
  }
  // Follow a runtime language switch (there is no language-change push): re-probe
  // and, if the language changed, reload the open window to the same page in the
  // new language. A full reload is required — the in-place API keeps the old shell.
  void refreshHelpLang().then(async (fresh) => {
    if (fresh === lang) return;
    const refined: HelpTarget = name ? await resolveHelpTarget(name) : (resolved ?? {});
    navigateHelpWindowIfOpen(refined, fresh, true);
  });
}
//=============================================================================
function openHelpInPanel(topic?: string, target?: { open?: string; search?: string }): void {
  ensureCorePanel('help');
  if (topic || target?.open || target?.search) {
    const detail = { topic, open: target?.open, search: target?.search };
    setTimeout(() => window.dispatchEvent(new CustomEvent('nelson-gui.help-topic', { detail })), 0);
  }
}
//=============================================================================
export function ensureCorePanel(id: string): void {
  if (!api) return;
  const existing = api.getPanel(id);
  if (existing) {
    focusPanel(existing);
    return;
  }
  const component = CORE_PANEL_COMPONENTS[id];
  if (!component) return;
  const panel = api.addPanel({
    id,
    component,
    title: corePanelTitle(id),
    minimumWidth: id === 'files' || id === 'workspace' ? 260 : undefined,
    initialWidth: id === 'files' ? 320 : undefined,
    position: corePosition(id),
  });
  focusPanel(panel);
  window.requestAnimationFrame(() => {
    if (api?.getPanel(id) === panel) focusPanel(panel);
  });
}
//=============================================================================
export type PanelToggleTransition = 'open' | 'focus' | 'close';
export function panelToggleTransition(visible: boolean, active: boolean): PanelToggleTransition {
  if (!visible) return 'open';
  return active ? 'close' : 'focus';
}
//=============================================================================
export function toggleCorePanel(id: string): void {
  if (!api) return;
  const panel = api.getPanel(id);
  const transition = panelToggleTransition(!!panel, api.activePanel?.id === id);
  switch (transition) {
    case 'open':
      ensureCorePanel(id);
      break;
    case 'close':
      panel?.api.close();
      break;
    case 'focus':
      if (panel) focusPanel(panel);
      break;
  }
}
//=============================================================================
export function panelState(id: string): { visible: boolean; active: boolean } {
  return { visible: !!api?.getPanel(id), active: api?.activePanel?.id === id };
}
//=============================================================================
export function listOpenPanels(): { id: string; title: string }[] {
  return (api?.panels ?? []).map((panel) => ({ id: panel.id, title: panel.title ?? panel.id }));
}
//=============================================================================
export function focusPanelById(id: string): void {
  const panel = api?.getPanel(id);
  if (panel) focusPanel(panel);
}
//=============================================================================
export function tilePanels(): void {
  if (!api || api.panels.length < 2) return;
  const panels = [...api.panels];
  for (let index = 1; index < panels.length; index++) {
    panels[index].api.moveTo({ group: panels[index - 1].group, position: 'right' });
  }
}
//=============================================================================
