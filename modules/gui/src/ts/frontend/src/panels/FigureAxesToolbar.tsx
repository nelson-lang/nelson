//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useEffect, useState } from 'react';
import type { FigureTool } from '../rpc/figureTypes';
import type { RotatableAxes } from '../rpc/types';
import { DesktopIcon } from '../components/DesktopIcon';
import { t } from '../i18n';
import {
  AXES_TOOLBAR_ICONS,
  axesToolbarButtons,
  axesToolbarInside,
  axesToolbarPress,
  axesToolbarPressed,
  AXES_TOOLBAR_TOOLTIPS,
  isAxesToolbarButton,
} from './axesToolbarModel';
import type { AxesToolbarButton, AxesToolbarItem } from './axesToolbarModel';
import { buttonIconUrl } from './buttonIcon';
import { FIGURE_EXPORT_FORMATS, figureExportSaveLabel } from './useFigureExport';
//=============================================================================
// How long the toolbar stays once the pointer leaves its axes, so it can be reached.
const LINGER_MS = 700;
//=============================================================================
// label: the name of the button; hint: its tooltip, which says how the mode works
const BUTTONS: Record<AxesToolbarButton, { label: () => string; hint?: () => string }> = {
  export: { label: () => t('Export') },
  brush: {
    label: () => `${t('&Brush')} (B)`,
    hint: () =>
      t(
        'Brush (B): drag a box or click to mark data, Shift to add; right-click to edit the marked data'
      ),
  },
  datacursor: {
    label: () => t('Data tips'),
    hint: () => t('Inspect: hover or click to read a data point; drag to pan (2D) or rotate (3D)'),
  },
  rotate: {
    label: () => `${t('&Rotate')} (R)`,
    hint: () => t('Rotate (R): change the 3D orientation of the selected subplot'),
  },
  pan: {
    label: () => `${t('&Pan')} (P)`,
    hint: () => t('Pan (P): drag to move the view inside the axes; keep the subplot in place'),
  },
  zoomin: {
    label: () => `${t('Zoom in')} (Z)`,
    hint: () =>
      t('Zoom (Z): scroll, or drag a box to zoom in; click to zoom in, Shift-click to zoom out'),
  },
  zoomout: { label: () => t('Zoom out') },
  restoreview: { label: () => t('Restore view') },
};
//=============================================================================
// The face of a button: the icon the page draws for a name, or the image of the user.
function ButtonFace({ item }: { item: AxesToolbarItem }): JSX.Element | null {
  const entry = item.entry;
  const name = entry ? entry.iconName : item.builtin;
  if (isAxesToolbarButton(name)) {
    const icon = AXES_TOOLBAR_ICONS[name];
    return <DesktopIcon name={icon} size={16} />;
  }
  const url = entry ? entry.iconUrl || buttonIconUrl(entry.icon) : null;
  return url ? (
    <img src={url} alt="" draggable={false} style={{ maxWidth: 16, maxHeight: 16 }} />
  ) : null;
}
//=============================================================================
interface Props {
  axes: RotatableAxes[];
  // the axes under the pointer
  hovered: number | null;
  tool: FigureTool;
  // the zoom mode zooms out
  zoomOut: boolean;
  setTool: (tool: FigureTool) => void;
  selectAxes: (handle: number) => void;
  action: (request: Record<string, unknown>) => void;
  // a click on a button object of the engine: it runs its callback
  buttonClick: (handle: number) => void;
  // a builtin button whose toolbar has a SelectionChangedFcn
  buttonSelect: (handle: number) => void;
  // the figure height in pixels
  figureHeight: number;
  exportFigure: (format: string) => void;
  saveAs: () => void;
  saveAsLabel: string;
}
//=============================================================================
export function FigureAxesToolbar(props: Props): JSX.Element {
  const [linger, setLinger] = useState<number | null>(null);
  const [over, setOver] = useState<number | null>(null);
  const [menu, setMenu] = useState<number | null>(null);
  useEffect(() => {
    if (props.hovered !== null) {
      setLinger(props.hovered);
      return;
    }
    const timer = setTimeout(() => setLinger(null), LINGER_MS);
    return () => clearTimeout(timer);
  }, [props.hovered]);

  const hovered = over ?? menu ?? props.hovered ?? linger;
  const press = (item: AxesToolbarItem, axesHandle: number) => {
    props.selectAxes(axesHandle);
    const button = item.builtin;
    if (!button) {
      if (item.entry) props.buttonClick(item.entry.handle);
      return;
    }
    if (item.entry?.selection) props.buttonSelect(item.entry.handle);
    if (button === 'export') {
      setMenu(menu === axesHandle ? null : axesHandle);
      return;
    }
    const effect = axesToolbarPress(button, axesHandle, props.tool, props.zoomOut);
    if (!effect) return;
    if ('tool' in effect) props.setTool(effect.tool);
    else props.action(effect.request);
  };
  const exportAs = (run: () => void) => {
    setMenu(null);
    run();
  };
  return (
    <>
      {props.axes.map((axis) => {
        const buttons = axesToolbarButtons(axis);
        // only while the pointer is on the axes or on the toolbar
        if (buttons.length === 0 || hovered !== axis.handle) return null;
        const inside = axesToolbarInside(axis, props.figureHeight);
        return (
          <div
            key={axis.handle}
            className={`figure-axes-toolbar${inside ? ' figure-axes-toolbar--inside' : ''}`}
            role="toolbar"
            aria-label={t('Axes toolbar')}
            data-axes-handle={axis.handle}
            style={{
              left: `${(axis.rect[0] + axis.rect[2]) * 100}%`,
              top: `${axis.rect[1] * 100}%`,
            }}
            onMouseEnter={() => setOver(axis.handle)}
            onMouseLeave={() => setOver(null)}
            // the buttons are not a press on the figure
            onMouseDown={(event) => event.stopPropagation()}
            onDoubleClick={(event) => event.stopPropagation()}
            onContextMenu={(event) => event.stopPropagation()}
          >
            {buttons.map((item) => {
              const button = item.builtin;
              // a button of axtoolbar keeps the words of the page unless its tooltip was set
              const own =
                item.entry && !(button && item.entry.tooltip === AXES_TOOLBAR_TOOLTIPS[button]);
              const label = own
                ? (item.entry?.tooltip ?? '')
                : button
                  ? BUTTONS[button].label()
                  : '';
              const hint = (!own && button && BUTTONS[button].hint?.()) || label;
              const pressed = button
                ? axesToolbarPressed(button, props.tool, props.zoomOut)
                : item.entry?.kind === 'state'
                  ? !!item.entry.value
                  : undefined;
              // the mode on is not allowed in this axes (setAllowAxesZoom and the like):
              // its button shows it, a click still ends the mode
              const blocked = !!pressed && !!button && axis.modeAllowed === false;
              return (
                <button
                  key={item.key}
                  className="figure-axes-toolbar__button"
                  data-button={button ?? item.entry?.kind}
                  data-handle={item.entry?.handle}
                  aria-label={label || undefined}
                  title={hint || undefined}
                  aria-pressed={pressed}
                  aria-disabled={blocked || undefined}
                  aria-expanded={button === 'export' ? menu === axis.handle : undefined}
                  onClick={() => press(item, axis.handle)}
                >
                  <ButtonFace item={item} />
                </button>
              );
            })}
            {menu === axis.handle && (
              <div className="figure-axes-toolbar__menu" role="menu">
                <button role="menuitem" onClick={() => exportAs(props.saveAs)}>
                  {props.saveAsLabel}
                </button>
                {FIGURE_EXPORT_FORMATS.map((format) => (
                  <button
                    key={format}
                    role="menuitem"
                    onClick={() => exportAs(() => props.exportFigure(format))}
                  >
                    {figureExportSaveLabel(format)}
                  </button>
                ))}
              </div>
            )}
          </div>
        );
      })}
    </>
  );
}
//=============================================================================
