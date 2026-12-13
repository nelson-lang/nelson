//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { FigureInsertGallery } from './FigureInsertGallery';
import type { AnnotationItem, InsertState } from './insertGalleryModel';
import { useEffect, useLayoutEffect, useRef, useState } from 'react';
import { DesktopIcon } from '../components/DesktopIcon';
import { t, tf } from '../i18n';
import { toolbarDenseSteps, useToolbarDensity } from './figureToolbarDensity';
import { FIGURE_EXPORT_FORMATS, figureExportSaveLabel } from './useFigureExport';
//=============================================================================
interface Props {
  is3d: boolean;
  view?: [number, number];
  detailsVisible: boolean;
  toggleDetails: () => void;
  // The toolbar of the figure is hidden: no navigation tools, no details bar toggle.
  toolbarHidden?: boolean;
  // A figure window with its toolbar hidden draws no tool row at all.
  rowHidden?: boolean;
  inspectorOpen: boolean;
  toggleInspector: () => void;
  maximized: boolean;
  toggleMaximize?: () => void;
  onAction: (request: Record<string, unknown>) => void;
  exportFigure: (format: string, scale: number, preview: boolean) => void;
  exporting: boolean;
  saveAs: () => void;
  saveAsLabel?: string;
  print: () => void;
  // the figure as a picture in the clipboard
  copyFigure: () => void;
  refresh: () => void;
  detach: () => void;
  detachLabel: string;
  canUndo?: boolean;
  canRedo?: boolean;
  // the plot edit mode: selection of the objects of the figure
  editMode?: boolean;
  toggleEdit?: () => void;
  // the insert gallery; absent where the figure cannot be edited
  insertGallery?: {
    loadState: () => Promise<InsertState | null>;
    insert: (item: string) => Promise<void>;
    annotate: (item: AnnotationItem) => void;
  };
}
//=============================================================================
export function FigureToolbar(props: Props) {
  const [menu, setMenu] = useState<'export' | 'more' | 'insert' | null>(null);
  const [format, setFormat] = useState('png');
  const [scale, setScale] = useState('1');
  const root = useRef<HTMLDivElement>(null);
  const row = useRef<HTMLDivElement>(null);
  const density = useToolbarDensity(
    root,
    row,
    `${props.is3d}|${!!props.toolbarHidden}|${!!props.toggleMaximize}`
  );
  useEffect(() => {
    if (!menu) return;
    const outside = (event: MouseEvent) => {
      if (!root.current?.contains(event.target as Node)) setMenu(null);
    };
    const escape = (event: KeyboardEvent) => {
      if (event.key === 'Escape') setMenu(null);
    };
    document.addEventListener('mousedown', outside);
    document.addEventListener('keydown', escape);
    return () => {
      document.removeEventListener('mousedown', outside);
      document.removeEventListener('keydown', escape);
    };
  }, [menu]);
  // An open menu ends above the bottom of the figure panel and of the window, and scrolls
  // inside when it holds more; a small figure window then keeps every item in reach.
  useLayoutEffect(() => {
    const header = root.current;
    if (!menu || !header) return;
    const fit = () => {
      const open = header.querySelector<HTMLElement>('.figure-workspace-menu');
      if (open) header.style.setProperty('--figure-menu-room', `${figureMenuRoom(open)}px`);
    };
    fit();
    window.addEventListener('resize', fit);
    return () => window.removeEventListener('resize', fit);
  }, [menu]);
  if (props.rowHidden) return null;
  return (
    <div className="figure-workspace-header" ref={root} data-dense={toolbarDenseSteps(density)}>
      <div className="figure-panel__toolbar figure-workspace-heading" ref={row}>
        {!props.toolbarHidden && <FigureNavigation {...props} />}
        <div className="figure-workspace-actions">
          {props.toggleEdit && (
            <button
              className="figure-workspace-edit"
              aria-label={t('Edit Plot')}
              title={t('Edit Plot: click or drag a box to select objects, Shift to add or remove')}
              aria-pressed={!!props.editMode}
              onClick={props.toggleEdit}
            >
              <DesktopIcon name="plotedit" size={17} />
            </button>
          )}
          {props.insertGallery && (
            <button
              className="figure-workspace-insert"
              aria-label={t('Insert')}
              title={t('Insert labels, legend, colorbar, grids, annotations or a light')}
              aria-expanded={menu === 'insert'}
              onClick={() => setMenu(menu === 'insert' ? null : 'insert')}
            >
              <DesktopIcon name="add" size={17} />
              <span className="figure-tool-label figure-tool-label--secondary">{t('Insert')}</span>
            </button>
          )}
          <button
            className="figure-workspace-history"
            aria-label={t('Undo figure edit')}
            title={t('Undo (Ctrl/Cmd+Z)')}
            disabled={!props.canUndo}
            onClick={() => props.onAction({ action: 'undo' })}
          >
            <DesktopIcon name="undo" size={17} />
          </button>
          <button
            className="figure-workspace-history"
            aria-label={t('Redo figure edit')}
            title={t('Redo (Ctrl/Cmd+Shift+Z)')}
            disabled={!props.canRedo}
            onClick={() => props.onAction({ action: 'redo' })}
          >
            <DesktopIcon name="redo" size={17} />
          </button>
          <button
            className="figure-workspace-properties"
            aria-expanded={props.inspectorOpen}
            aria-label={t('Properties')}
            title={t('Properties')}
            onClick={props.toggleInspector}
          >
            <DesktopIcon name="workspace" size={17} />
            <span className="figure-tool-label figure-tool-label--secondary">
              {t('Properties')}
            </span>
          </button>
          {props.toggleMaximize && (
            <button
              onClick={props.toggleMaximize}
              title={props.maximized ? t('Restore') : t('Full window')}
              aria-label={props.maximized ? t('Restore') : t('Full window')}
            >
              <DesktopIcon name={props.maximized ? 'restore' : 'maximize'} size={17} />
            </button>
          )}
          <button
            aria-label={t('More figure actions')}
            aria-expanded={menu === 'more'}
            onClick={() => setMenu(menu === 'more' ? null : 'more')}
          >
            <DesktopIcon name="more" size={17} />
          </button>
          <button
            className="figure-export-primary"
            title={t(
              'Export PNG, SVG or PDF to your computer as a download, without the desktop interface'
            )}
            aria-expanded={menu === 'export'}
            disabled={props.exporting}
            onClick={() => setMenu(menu === 'export' ? null : 'export')}
          >
            {t('Export')}
            <span className="figure-export-chevron">
              <DesktopIcon name="down" size={14} />
            </span>
          </button>
        </div>
      </div>
      {menu === 'more' && <FigureMoreMenu props={props} close={() => setMenu(null)} />}
      {menu === 'insert' && props.insertGallery && (
        <FigureInsertGallery {...props.insertGallery} close={() => setMenu(null)} />
      )}
      {menu === 'export' && (
        <FigureExportMenu
          props={props}
          close={() => setMenu(null)}
          format={format}
          setFormat={setFormat}
          scale={scale}
          setScale={setScale}
        />
      )}
    </div>
  );
}
//=============================================================================
// Fit, Restore view and the view presets; the modes are on the toolbar of each axes.
function FigureNavigation(props: Props) {
  return (
    <div className="figure-workspace-tools" role="group" aria-label={t('Figure navigation')}>
      <div className="figure-workspace-viewtools">
        <FigureViewTools props={props} />
      </div>
    </div>
  );
}
//=============================================================================
// Fit, Restore view and the view presets: on the toolbar, or in the ••• menu
// when the toolbar is at its densest.
const VIEW_PRESETS: Record<string, [number, number]> = {
  '3d': [-37.5, 30],
  xy: [0, 90],
  xz: [0, 0],
  yz: [90, 0],
};
function FigureViewTools({ props, close }: { props: Props; close?: () => void }) {
  const view = props.view;
  const preset =
    Object.entries(VIEW_PRESETS).find(
      ([, v]) => view && Math.abs(v[0] - view[0]) < 0.01 && Math.abs(v[1] - view[1]) < 0.01
    )?.[0] ?? 'free';
  const act = (request: Record<string, unknown>) => {
    props.onAction(request);
    close?.();
  };
  return (
    <>
      <button
        title={t(
          'Fit (F): fit the selected axes to data and keep the current orientation. Double-click a subplot to fit it.'
        )}
        aria-label={t('Fit')}
        onClick={() => act({ action: 'fit' })}
      >
        <DesktopIcon name="zoomfit" size={17} />
        <span className="figure-tool-label figure-tool-label--secondary">{t('Fit')}</span>
      </button>
      <button
        title={t('Restore the saved orientation, camera and limits of the selected subplot')}
        aria-label={t('Restore view')}
        onClick={() => act({ action: 'restore' })}
      >
        <DesktopIcon name="home" size={17} />
        <span className="figure-tool-label figure-tool-label--secondary">{t('Restore view')}</span>
      </button>
      {props.is3d && (
        <label className="figure-view-preset">
          <span className="figure-view-label">{t('View')}</span>
          <select
            aria-label={t('View preset')}
            value={preset}
            onChange={(event) => {
              const v = VIEW_PRESETS[event.target.value];
              if (v)
                act({
                  action: 'view',
                  azimuth: v[0],
                  elevation: v[1],
                  resetCamera: true,
                });
            }}
          >
            <option value="free">{t('Custom')}</option>
            <option value="3d">{t('Default 3D')}</option>
            <option value="xy">{t('Top · XY')}</option>
            <option value="xz">{t('Front · XZ')}</option>
            <option value="yz">{t('Side · YZ')}</option>
          </select>
        </label>
      )}
    </>
  );
}
//=============================================================================
function FigureMoreMenu({ props, close }: { props: Props; close: () => void }) {
  const act = (request: Record<string, unknown>) => {
    props.onAction(request);
    close();
  };
  return (
    <div className="figure-workspace-menu" role="group" aria-label={t('More figure actions')}>
      {!props.toolbarHidden && (
        <div className="figure-more-viewtools">
          <FigureViewTools props={props} close={close} />
        </div>
      )}
      <div className="figure-more-dense">
        <button disabled={!props.canUndo} onClick={() => act({ action: 'undo' })}>
          <DesktopIcon name="undo" size={17} />
          {t('Undo')}
        </button>
        <button disabled={!props.canRedo} onClick={() => act({ action: 'redo' })}>
          <DesktopIcon name="redo" size={17} />
          {t('Redo')}
        </button>
        <button
          aria-expanded={props.inspectorOpen}
          onClick={() => {
            props.toggleInspector();
            close();
          }}
        >
          <DesktopIcon name="workspace" size={17} />
          {t('Properties')}
        </button>
      </div>
      <button aria-label={t('Zoom in')} onClick={() => act({ action: 'zoom', factor: 1.25 })}>
        {t('Zoom in')}
      </button>
      <button aria-label={t('Zoom out')} onClick={() => act({ action: 'zoom', factor: 0.8 })}>
        {t('Zoom out')}
      </button>
      {!props.toolbarHidden && (
        <button
          aria-pressed={props.detailsVisible}
          onClick={() => {
            props.toggleDetails();
            close();
          }}
        >
          {t('Plot details bar')}
        </button>
      )}
      <button
        title={t('Replace the reference for Restore view with the selected subplot’s current view')}
        onClick={() => act({ action: 'reference' })}
      >
        {t('Use current view as reference')}
      </button>
      <button
        onClick={() => {
          props.print();
          close();
        }}
      >
        <DesktopIcon name="print" size={17} />
        {t('Print figure')}
      </button>
      <button
        disabled={props.exporting}
        onClick={() => {
          props.copyFigure();
          close();
        }}
      >
        <DesktopIcon name="copy" size={17} />
        {t('Copy figure')}
      </button>
      <button
        onClick={() => {
          props.refresh();
          close();
        }}
      >
        <DesktopIcon name="refresh" size={17} />
        {t('Refresh')}
      </button>
      <button
        title={props.detachLabel}
        onClick={() => {
          props.detach();
          close();
        }}
      >
        <DesktopIcon name="undock" size={17} />
        {props.detachLabel}
      </button>
    </div>
  );
}
//=============================================================================
function FigureExportMenu({
  props,
  close,
  format,
  setFormat,
  scale,
  setScale,
}: {
  props: Props;
  close: () => void;
  format: string;
  setFormat: (value: string) => void;
  scale: string;
  setScale: (value: string) => void;
}) {
  return (
    <div className="figure-workspace-menu" role="group" aria-label={t('Export figure')}>
      <strong>{t('Export figure')}</strong>
      <button
        title={
          props.saveAsLabel === t('Save to workspace…')
            ? t(
                'Save in the browser workspace (virtual filesystem). Use Export to download to your computer.'
              )
            : t('Save the current figure to a local file on this computer')
        }
        onClick={() => {
          props.saveAs();
          close();
        }}
      >
        <DesktopIcon name="save" size={17} />
        {props.saveAsLabel ?? t('Save as…')}
      </button>
      <label>
        {t('Format')}
        <select
          aria-label={t('Format')}
          value={format}
          onChange={(event) => setFormat(event.target.value)}
        >
          {FIGURE_EXPORT_FORMATS.map((value) => (
            <option key={value} value={value}>
              {value.toUpperCase()}
            </option>
          ))}
        </select>
      </label>
      {format === 'png' && (
        <label>
          {t('Resolution')}
          <select
            aria-label={t('Resolution')}
            value={scale}
            onChange={(event) => setScale(event.target.value)}
          >
            <option value="1">{t('Current size')}</option>
            <option value="2">{tf('%1× resolution', 2)}</option>
            <option value="3">{tf('%1× resolution', 3)}</option>
          </select>
        </label>
      )}
      <span className="figure-workspace-muted">
        {t('Current view, without the desktop interface.')}
      </span>
      <button
        disabled={props.exporting}
        onClick={() => props.exportFigure(format, Number(scale), true)}
      >
        {t('Preview')}
      </button>
      <button
        disabled={props.exporting}
        onClick={() => {
          props.exportFigure(format, Number(scale), false);
          close();
        }}
      >
        {figureExportSaveLabel(format)}
      </button>
    </div>
  );
}
//=============================================================================
// Height an open menu can take: from its top to the bottom of the figure panel or of the
// window, whichever comes first, less a margin; never so little that nothing shows. It is
// a max-height, so the padding and border of a content-box menu come off it.
function figureMenuRoom(menu: HTMLElement): number {
  const panel = menu.closest('.figure-panel');
  const bottom = Math.min(
    window.innerHeight,
    panel ? panel.getBoundingClientRect().bottom : window.innerHeight
  );
  const style = getComputedStyle(menu);
  const frame =
    style.boxSizing === 'border-box'
      ? 0
      : [style.paddingTop, style.paddingBottom, style.borderTopWidth, style.borderBottomWidth]
          .map((value) => parseFloat(value) || 0)
          .reduce((sum, value) => sum + value, 0);
  return Math.max(80, Math.floor(bottom - menu.getBoundingClientRect().top - 8 - frame));
}
//=============================================================================
