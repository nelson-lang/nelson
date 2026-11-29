//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { memo, useEffect, useRef, useState, type CSSProperties } from 'react';
import type { MenuNode, TreeNode, UIControl } from '../rpc/types';
import { ContextMenuPopup } from './FigureMenuBar';
import { buttonIconUrl } from './buttonIcon';
import { buttonLabelPlacement } from './buttonLabelPlacement';
import { controlToSvg } from './figureSvg';
import { FigureSliderControl } from './FigureSliderControl';
//=============================================================================
type ContextState = { items: MenuNode[]; x: number; y: number };
function TreeNodes({
  nodes,
  selected,
  onSelect,
  onToggle,
}: {
  nodes: TreeNode[];
  selected: number | null;
  onSelect: (handle: number) => void;
  onToggle: (handle: number, expanded: boolean) => void;
}): JSX.Element {
  const label = (n: TreeNode): JSX.Element => (
    <span
      style={{
        cursor: 'pointer',
        padding: '0 4px',
        borderRadius: 2,
        background: n.handle != null && n.handle === selected ? '#cde3ff' : 'transparent',
      }}
      onClick={(e) => {
        e.stopPropagation();
        if (n.handle != null) onSelect(n.handle);
      }}
    >
      {n.text}
    </span>
  );
  return (
    <ul style={{ listStyle: 'none', margin: 0, paddingLeft: 16 }}>
      {nodes.map((n, i) => (
        <li key={i}>
          {n.children && n.children.length > 0 ? (
            <details
              open={n.expanded === true}
              onToggle={(e) => {
                // report user toggles only: an engine update already matches the model
                const open = e.currentTarget.open;
                if (n.handle != null && open !== (n.expanded === true)) onToggle(n.handle, open);
              }}
            >
              <summary style={{ cursor: 'pointer' }}>{label(n)}</summary>
              <TreeNodes
                nodes={n.children}
                selected={selected}
                onSelect={onSelect}
                onToggle={onToggle}
              />
            </details>
          ) : (
            label(n)
          )}
        </li>
      ))}
    </ul>
  );
}
//=============================================================================
function TreeControl({
  c,
  box,
  onAction,
}: {
  c: UIControl;
  box: CSSProperties;
  onAction: ActionHandler;
}): JSX.Element {
  const nodes = c.data?.nodes ?? [];
  const [selected, setSelected] = useState<number | null>(null);
  return (
    <div
      key={c.handle}
      title={c.tooltip || undefined}
      className="figure-uicontrol"
      style={{ ...box, overflow: 'auto', background: c.background || '#fff', paddingLeft: 0 }}
    >
      <TreeNodes
        nodes={nodes}
        selected={selected}
        onSelect={(handle) => {
          setSelected(handle);
          onAction(c, 0, String(handle));
        }}
        onToggle={(handle, expanded) => onAction(c, expanded ? 1 : -1, String(handle))}
      />
    </div>
  );
}
//=============================================================================
// The true-color icon of a button: it fills the button, centred with its aspect
// ratio kept, over the BackgroundColor and under the label, like the static SVG face.
function buttonIconBackground(c: UIControl): CSSProperties {
  const url = buttonIconUrl(c.icon);
  if (!url) return {};
  return { background: `url("${url}") center / contain no-repeat ${c.background ?? ''}`.trim() };
}
//=============================================================================
type ActionHandler = (control: UIControl, value: number, text: string) => void;
function KnobControl({
  c,
  box,
  onAction,
}: {
  c: UIControl;
  box: CSSProperties;
  onAction: ActionHandler;
}): JSX.Element {
  const cx = c.w / 2;
  const cy = c.h / 2;
  // Pointer-to-value mapping uses screen angles (y down), 135deg (lower-left) to
  // 405deg (lower-right): the same screen points as the Qt-convention face below.
  const START = 135;
  const SWEEP = 270;
  const range = c.max - c.min || 1;
  const dragging = useRef(false);

  const valueFromEvent = (e: React.PointerEvent<SVGSVGElement>): number => {
    const rect = e.currentTarget.getBoundingClientRect();
    const deg =
      (Math.atan2(e.clientY - (rect.top + cy), e.clientX - (rect.left + cx)) * 180) / Math.PI;
    let rel = deg - START;
    while (rel < 0) rel += 360;
    while (rel >= 360) rel -= 360;
    // Snap the bottom dead zone to whichever end is closer.
    if (rel > SWEEP) rel = rel > SWEEP + (360 - SWEEP) / 2 ? 0 : SWEEP;
    return c.min + (rel / SWEEP) * range;
  };

  return (
    <svg
      key={c.handle}
      className="figure-uicontrol"
      style={{
        ...box,
        background: undefined,
        overflow: 'visible',
        cursor: c.enabled ? 'pointer' : 'default',
      }}
      viewBox={`0 0 ${c.w} ${c.h}`}
      onPointerDown={(e) => {
        if (!c.enabled) return;
        dragging.current = true;
        e.currentTarget.setPointerCapture(e.pointerId);
        onAction(c, valueFromEvent(e), c.text);
      }}
      onPointerMove={(e) => {
        if (dragging.current) onAction(c, valueFromEvent(e), c.text);
      }}
      onPointerUp={(e) => {
        dragging.current = false;
        e.currentTarget.releasePointerCapture(e.pointerId);
      }}
      // Reuse the exact SVG face the export draws (ticks, labels, pointer), in
      // local coordinates.
      dangerouslySetInnerHTML={{ __html: controlToSvg({ ...c, x: 0, y: 0 }) }}
    />
  );
}
//=============================================================================
function TableControl({
  c,
  box,
  onAction,
}: {
  c: UIControl;
  box: CSSProperties;
  onAction: ActionHandler;
}): JSX.Element {
  const columns = c.data?.columns ?? [];
  const rows = c.data?.rows ?? [];
  const editable = c.data?.editable ?? [];
  const rowLabels = c.data?.rowLabels ?? [];
  const rowColors = c.data?.rowColors?.length ? c.data.rowColors : ['rgb(255,255,255)'];
  const headerHeight = c.data?.headerHeight ?? 0;
  const rowHeight = c.data?.rowHeight ?? 22;
  const rowHeaderWidth = c.data?.rowHeaderWidth ?? 0;
  const numberedRows = c.data?.numberedRows ?? false;
  const styles = c.data?.styles ?? [];
  const cellStyles = c.data?.cellStyles ?? [];
  // Headers follow the figure theme; the empty area takes the first row color.
  const headerColor = c.data?.headerColor || 'rgb(245,245,245)';
  const headerTextColor = c.data?.headerTextColor || 'rgb(33,33,33)';
  const rowNumberColor = c.data?.rowNumberColor || 'rgb(114,114,114)';
  const emptyColor = c.data?.emptyColor || c.background || '#fff';
  const justify: Record<string, CSSProperties['justifyContent']> = {
    left: 'flex-start',
    center: 'center',
    right: 'flex-end',
  };
  const columnCount = Math.max(columns.length, ...rows.map((row) => row.length), 0);
  const widths = Array.from({ length: columnCount }, (_, i) => {
    const width = c.data?.columnWidths?.[i];
    return typeof width === 'number' && Number.isFinite(width) && width > 0 ? width : 76;
  });
  // The frame draws the left and right edges: a cell owns its right and bottom
  // grid lines, the last column has none on the right when it reaches the frame.
  const grid = '1px solid rgb(125,125,125)';
  const fillsWidth = rowHeaderWidth + widths.reduce((sum, w) => sum + w, 0) >= c.w - 1;
  const framed = (i: number) => fillsWidth && i === columnCount - 1;
  const columnStyle = (i: number): CSSProperties => ({
    flex: 'none',
    boxSizing: 'border-box',
    width: framed(i) ? widths[i] - 1 : widths[i],
    borderRight: framed(i) ? undefined : grid,
    borderBottom: grid,
    overflow: 'hidden',
    whiteSpace: 'nowrap',
    padding: '0 4px',
  });
  // Both headers keep the same font whatever the table font.
  const headerFont: CSSProperties = {
    fontFamily: '"Segoe UI", Helvetica, Arial, sans-serif',
    fontSize: 12,
    fontWeight: 600,
    fontStyle: 'normal',
    color: headerTextColor,
  };
  const rowHeaderStyle: CSSProperties = {
    ...headerFont,
    flex: 'none',
    boxSizing: 'border-box',
    width: rowHeaderWidth,
    borderRight: grid,
    borderBottom: grid,
    background: headerColor,
    overflow: 'hidden',
    whiteSpace: 'nowrap',
  };
  const rowStyle: CSSProperties = { display: 'flex', width: 'max-content' };
  // A cell edit carries its coordinates through the text channel as JSON.
  const sendEdit = (row: number, col: number, value: string) =>
    onAction(c, 0, JSON.stringify({ row, col, value }));
  return (
    <div
      key={c.handle}
      title={c.tooltip || undefined}
      className="figure-uicontrol"
      role="grid"
      style={{
        ...box,
        overflow: 'auto',
        background: emptyColor,
        border: grid,
        colorScheme: c.data?.dark ? 'dark' : undefined,
      }}
    >
      {headerHeight > 0 && columns.length > 0 && (
        <div role="row" style={{ ...rowStyle, height: headerHeight }}>
          {rowHeaderWidth > 0 && <div style={rowHeaderStyle} />}
          {columns.map((h, i) => (
            <div
              key={i}
              role="columnheader"
              style={{
                ...columnStyle(i),
                ...headerFont,
                display: 'flex',
                alignItems: 'center',
                background: headerColor,
              }}
            >
              {h}
            </div>
          ))}
        </div>
      )}
      {rows.map((row, ri) => (
        <div key={ri} role="row" style={{ ...rowStyle, height: rowHeight }}>
          {rowHeaderWidth > 0 && (
            <div
              role="rowheader"
              style={
                numberedRows
                  ? {
                      ...rowHeaderStyle,
                      fontWeight: 'normal',
                      color: rowNumberColor,
                      textAlign: 'center',
                      paddingTop: 4,
                    }
                  : { ...rowHeaderStyle, padding: '0 3px', display: 'flex', alignItems: 'center' }
              }
            >
              {rowLabels[ri] ?? ''}
            </div>
          )}
          {Array.from({ length: columnCount }, (_, ci) => {
            const v = row[ci] ?? '';
            const look =
              cellStyles[ri]?.[ci] !== undefined ? styles[cellStyles[ri][ci]] : undefined;
            const style: CSSProperties = {
              ...columnStyle(ci),
              display: 'flex',
              alignItems: 'center',
              background: look?.background || rowColors[ri % rowColors.length],
              ...(look && {
                color: look.color || undefined,
                fontWeight: look.bold ? 'bold' : 'normal',
                fontStyle: look.italic ? 'italic' : 'normal',
                fontFamily: look.fontFamily || undefined,
                justifyContent: justify[look.align] ?? 'flex-start',
                textAlign: look.align === 'center' || look.align === 'right' ? look.align : 'left',
              }),
            };
            return editable[ci] ? (
              <div key={ci} role="gridcell" style={{ ...style, padding: 0 }}>
                <input
                  defaultValue={v}
                  style={{
                    width: '100%',
                    height: '100%',
                    boxSizing: 'border-box',
                    border: 'none',
                    padding: '0 4px',
                    font: 'inherit',
                    color: 'inherit',
                    textAlign: 'inherit',
                    background: 'transparent',
                  }}
                  onBlur={(e) => {
                    if (e.target.value !== v) sendEdit(ri, ci, e.target.value);
                  }}
                  onKeyDown={(e) => {
                    if (e.key === 'Enter') e.currentTarget.blur();
                  }}
                />
              </div>
            ) : (
              <div key={ci} role="gridcell" style={style}>
                {v}
              </div>
            );
          })}
        </div>
      ))}
    </div>
  );
}
//=============================================================================
function GaugeControl({ c, box }: { c: UIControl; box: CSSProperties }): JSX.Element {
  return (
    <svg
      key={c.handle}
      className="figure-uicontrol"
      style={{ ...box, background: undefined, pointerEvents: 'none', overflow: 'visible' }}
      viewBox={`0 0 ${c.w} ${c.h}`}
      dangerouslySetInnerHTML={{ __html: controlToSvg({ ...c, x: 0, y: 0 }) }}
    />
  );
}
//=============================================================================
function SwitchControl({
  c,
  box,
  onAction,
}: {
  c: UIControl;
  box: CSSProperties;
  onAction: ActionHandler;
}): JSX.Element {
  const on = c.value >= 1;
  const offLabel = c.items?.[0] ?? 'Off';
  const onLabel = c.items?.[1] ?? 'On';
  const vertical = c.data?.vertical ?? false;

  // Rocker switches use a vertical authored rectangle. The SVG face is the same as
  // the figure export, so the live control has the native geometry and stays a real
  // accessible element.
  if (vertical) {
    return (
      <svg
        key={c.handle}
        className="figure-uicontrol"
        role="button"
        aria-label={`${offLabel}/${onLabel}`}
        aria-pressed={on}
        tabIndex={c.enabled ? 0 : -1}
        style={{
          ...box,
          background: undefined,
          overflow: 'visible',
          cursor: c.enabled ? 'pointer' : 'default',
        }}
        viewBox={`0 0 ${c.w} ${c.h}`}
        onClick={() => {
          if (c.enabled) onAction(c, on ? 0 : 1, c.text);
        }}
        onKeyDown={(e) => {
          if (c.enabled && (e.key === 'Enter' || e.key === ' ')) {
            e.preventDefault();
            onAction(c, on ? 0 : 1, c.text);
          }
        }}
        dangerouslySetInnerHTML={{ __html: controlToSvg({ ...c, x: 0, y: 0 }) }}
      />
    );
  }

  return (
    <div
      key={c.handle}
      title={c.tooltip || undefined}
      className="figure-uicontrol"
      style={{ ...box, display: 'flex', alignItems: 'center', gap: 6, background: undefined }}
    >
      <span style={{ position: 'absolute', right: 'calc(100% + 4px)', whiteSpace: 'nowrap' }}>
        {offLabel}
      </span>
      <button
        type="button"
        disabled={!c.enabled}
        onClick={() => onAction(c, on ? 0 : 1, c.text)}
        style={{
          position: 'relative',
          width: c.w,
          height: 20,
          flex: '0 0 auto',
          padding: 0,
          borderRadius: 10,
          border: '1px solid #8f8f8f',
          background: on ? '#0a84ff' : '#cccccc',
          cursor: c.enabled ? 'pointer' : 'default',
        }}
      >
        <span
          style={{
            position: 'absolute',
            top: 1,
            left: on ? c.w - 19 : 1,
            width: 16,
            height: 16,
            borderRadius: '50%',
            background: '#ffffff',
            transition: 'left 0.12s',
          }}
        />
      </button>
      <span style={{ position: 'absolute', left: 'calc(100% + 4px)', whiteSpace: 'nowrap' }}>
        {onLabel}
      </span>
    </div>
  );
}
//=============================================================================
// Real HTML widgets laid out over the canvas at the coordinates the engine reports.
// Other render backends blit a snapshot of the Qt widget into the picture, which
// cannot be clicked. A DOM element has focus, keyboard and accessibility like the
// rest of the desktop.
function FigureControlsImpl({
  controls,
  onAction,
  onMenuSelect,
  theme,
}: {
  controls: UIControl[];
  // figure Theme: a dark figure gets dark native chrome (popup lists, scroll bars)
  theme?: string;
  // value/text as the user left them; the engine stores them and runs Callback.
  onAction: (control: UIControl, value: number, text: string) => void;
  // a uicontextmenu item was chosen: run its MenuSelectedFcn by handle.
  onMenuSelect: (handle: number) => void;
}): JSX.Element {
  const [ctx, setCtx] = useState<ContextState | null>(null);
  const [pendingActionHandle, setPendingActionHandle] = useState<number | null>(null);
  const previousControlsRef = useRef(new Map<number, { text: string; value: number }>());
  useEffect(() => {
    if (pendingActionHandle !== null) {
      const previous = previousControlsRef.current.get(pendingActionHandle);
      const current = controls.find((control) => control.handle === pendingActionHandle);
      if (
        !current ||
        (previous && (previous.text !== current.text || previous.value !== current.value))
      ) {
        setPendingActionHandle(null);
      }
    }
    previousControlsRef.current = new Map(
      controls.map((control) => [control.handle, { text: control.text, value: control.value }])
    );
  }, [controls, pendingActionHandle]);
  const sendButtonAction = (control: UIControl, value: number, text: string) => {
    setPendingActionHandle(control.handle);
    window.setTimeout(() => {
      setPendingActionHandle((handle) => (handle === control.handle ? null : handle));
    }, 2000);
    onAction(control, value, text);
  };
  // A single right-click handler on the overlay finds the top-most control with
  // a uicontextmenu under the cursor (by box), so every widget style is covered
  // without threading a handler through each element. When none matches, the
  // event bubbles to the canvas for the figure-level context menu.
  const onOverlayContextMenu = (e: React.MouseEvent) => {
    const rect = (e.currentTarget as HTMLElement).getBoundingClientRect();
    const lx = e.clientX - rect.left;
    const ly = e.clientY - rect.top;
    for (let i = controls.length - 1; i >= 0; i--) {
      const c = controls[i];
      if (
        c.contextMenu &&
        c.contextMenu.length > 0 &&
        lx >= c.x &&
        lx <= c.x + c.w &&
        ly >= c.y &&
        ly <= c.y + c.h
      ) {
        e.preventDefault();
        // Don't also let the canvas open the figure-level context menu.
        e.stopPropagation();
        setCtx({ items: c.contextMenu, x: e.clientX, y: e.clientY });
        return;
      }
    }
  };
  return (
    <div
      style={{
        position: 'absolute',
        inset: 0,
        pointerEvents: 'none',
        colorScheme: theme === 'dark' ? 'dark' : undefined,
      }}
      onContextMenu={onOverlayContextMenu}
    >
      {controls.map((c) => {
        const box: CSSProperties = {
          position: 'absolute',
          left: c.x,
          top: c.y,
          width: c.w,
          height: c.h,
          fontSize: c.fontSize ? `${c.fontSize}px` : undefined,
          fontFamily: c.fontFamily || undefined,
          fontWeight: c.bold ? 'bold' : undefined,
          fontStyle: c.italic ? 'italic' : undefined,
          background: c.background || undefined,
          color: c.foreground || undefined,
          boxSizing: 'border-box',
          // Enable === 'inactive': keep the normal (non-greyed) look but ignore
          // pointer input, so the control is visible yet not clickable/editable.
          pointerEvents: c.inactive ? 'none' : 'auto',
        };
        const common = {
          title: c.tooltip || undefined,
          disabled: !c.enabled,
          style: box,
          className: 'figure-uicontrol',
        };
        switch (c.style) {
          case 'text':
            return (
              <span
                key={c.handle}
                title={c.tooltip || undefined}
                style={{
                  ...box,
                  display: 'flex',
                  // text sits at the top and keeps repeated spaces, as in the native window
                  alignItems: 'flex-start',
                  whiteSpace: 'pre-wrap',
                  justifyContent: flexAlign(c.hAlign),
                  textAlign: textAlign(c.hAlign),
                }}
                className="figure-uicontrol figure-uicontrol--label"
              >
                {c.text}
              </span>
            );
          case 'edit':
            return (
              <input
                key={c.handle}
                {...common}
                style={{ ...box, textAlign: textAlign(c.hAlign) }}
                type="text"
                defaultValue={c.text}
                onBlur={(e) => onAction(c, c.value, e.target.value)}
                onKeyDown={(e) => {
                  if (e.key === 'Enter') onAction(c, c.value, e.currentTarget.value);
                }}
              />
            );
          case 'spinner':
            return (
              <input
                key={c.handle}
                {...common}
                type="number"
                defaultValue={c.text}
                min={Number.isFinite(c.min) ? c.min : undefined}
                max={Number.isFinite(c.max) ? c.max : undefined}
                onBlur={(e) => onAction(c, 0, e.target.value)}
                onKeyDown={(e) => {
                  if (e.key === 'Enter') onAction(c, 0, e.currentTarget.value);
                }}
              />
            );
          case 'checkbox':
          case 'radiobutton':
            return (
              <label
                key={c.handle}
                title={c.tooltip || undefined}
                style={{ ...box, display: 'flex', alignItems: 'center', gap: 4 }}
                className="figure-uicontrol"
              >
                <input
                  type={c.style === 'checkbox' ? 'checkbox' : 'radio'}
                  checked={c.value >= c.max}
                  disabled={!c.enabled}
                  onChange={(e) => onAction(c, e.target.checked ? c.max : c.min, c.text)}
                />
                {c.text}
              </label>
            );
          case 'slider':
            if (c.data?.major && !c.data.range) {
              return (
                <FigureSliderControl key={c.handle} control={c} box={box} onAction={onAction} />
              );
            }
            return (
              <input
                key={c.handle}
                {...common}
                type="range"
                min={c.min}
                max={c.max}
                step={(c.max - c.min) / 100 || 1}
                defaultValue={c.value}
                onChange={(e) => onAction(c, Number(e.target.value), c.text)}
              />
            );
          case 'popupmenu':
            return (
              <select
                key={c.handle}
                {...common}
                value={String(Math.max(1, Math.round(c.value)))}
                onChange={(e) => onAction(c, Number(e.target.value), c.text)}
              >
                {(c.items ?? [c.text]).map((item, i) => (
                  <option key={item + i} value={i + 1}>
                    {item}
                  </option>
                ))}
              </select>
            );
          case 'listbox': {
            const multi = c.data?.multiselect ?? false;
            const selected = c.data?.selected ?? [Math.round(c.value)];
            // Send the selected 1-based indices as JSON; the engine rebuilds
            // Value/ValueIndex (a cell array for multi-select).
            const sendSelection = (e: { target: HTMLSelectElement }) =>
              onAction(
                c,
                0,
                JSON.stringify(Array.from(e.target.selectedOptions).map((o) => Number(o.value)))
              );
            return (
              <select
                key={c.handle}
                {...common}
                multiple={multi}
                size={Math.max(2, Math.floor(c.h / 18))}
                value={multi ? selected.map(String) : String(selected[0] ?? 1)}
                onChange={sendSelection}
              >
                {(c.items ?? []).map((item, i) => (
                  <option key={item + i} value={i + 1}>
                    {item}
                  </option>
                ))}
              </select>
            );
          }
          case 'date':
            return (
              <input
                key={c.handle}
                {...common}
                type="date"
                defaultValue={c.text}
                onChange={(e) => onAction(c, 0, e.target.value)}
              />
            );
          case 'lamp': {
            // Only the disc is painted: the corners keep the parent colour.
            const d = Math.max(0, Math.min(c.w, c.h) - 2);
            return (
              <span
                key={c.handle}
                title={c.tooltip || undefined}
                style={{ ...box, background: undefined }}
              >
                <span
                  style={{
                    position: 'absolute',
                    left: 1,
                    top: 1,
                    width: d,
                    height: d,
                    boxSizing: 'border-box',
                    borderRadius: '50%',
                    border: '1px solid rgb(120,120,120)',
                    background: c.background || undefined,
                  }}
                />
              </span>
            );
          }
          case 'knob':
            return <KnobControl key={c.handle} c={c} box={box} onAction={onAction} />;
          case 'gauge':
            return <GaugeControl key={c.handle} c={c} box={box} />;
          case 'table':
            return <TableControl key={c.handle} c={c} box={box} onAction={onAction} />;
          case 'tree':
            return <TreeControl key={c.handle} c={c} box={box} onAction={onAction} />;
          case 'tabgroup': {
            const tabs = c.items ?? [];
            const sel = Math.round(c.value);
            const tabLocation = (c.data?.tabLocation ?? 'top').toLowerCase();
            const vertical = tabLocation === 'left' || tabLocation === 'right';
            const barSize = c.data?.tabBarSize;
            // Bar and borders follow the figure theme; a title takes the ForegroundColor
            // of its tab and the selected button the color of its page.
            const barColor = c.data?.barColor || '#ececec';
            const borderColor = c.data?.borderColor || '#b0b0b0';
            const tabColors = c.data?.tabColors ?? [];
            const tabBackgrounds = c.data?.tabBackgrounds ?? [];
            return (
              <div
                key={c.handle}
                className="figure-uicontrol"
                style={{
                  ...box,
                  border: `1px solid ${borderColor}`,
                  overflow: 'visible',
                  pointerEvents: 'none',
                }}
              >
                <div
                  style={{
                    position: 'absolute',
                    zIndex: 2,
                    ...(tabLocation === 'bottom'
                      ? { bottom: 0, left: 0 }
                      : tabLocation === 'left'
                      ? { left: 0, top: 0 }
                      : tabLocation === 'right'
                      ? { right: 0, top: 0 }
                      : { left: 0, top: 0 }),
                    display: 'flex',
                    flexDirection: vertical ? 'column' : 'row',
                    background: barColor,
                    pointerEvents: 'auto',
                  }}
                >
                  {tabs.map((t, i) => (
                    <button
                      key={i}
                      onClick={() => onAction(c, i + 1, t)}
                      style={{
                        padding: barSize ? '0 12px' : '3px 12px',
                        boxSizing: 'border-box',
                        ...(barSize ? (vertical ? { width: barSize } : { height: barSize }) : {}),
                        border: `1px solid ${borderColor}`,
                        ...(vertical
                          ? { borderRight: 'none', marginBottom: 2 }
                          : tabLocation === 'bottom'
                          ? { borderTop: 'none', marginRight: 2 }
                          : { borderBottom: 'none', marginRight: 2 }),
                        // Only the background marks the selected tab: its label keeps the
                        // same weight, so no tab changes width and the bar never moves.
                        background: i + 1 === sel ? tabBackgrounds[i] || '#fff' : barColor,
                        color: tabColors[i] || undefined,
                        fontWeight: 400,
                        cursor: 'pointer',
                      }}
                    >
                      {t}
                    </button>
                  ))}
                </div>
              </div>
            );
          }
          case 'frame':
            // A classic uicontrol frame is a decorative backdrop. Controls sit on top of
            // it, so it must not intercept their pointer events.
            return (
              <div
                key={c.handle}
                title={c.tooltip || undefined}
                className="figure-uicontrol"
                style={{
                  ...box,
                  border: `1px solid ${c.foreground || '#7d7d7d'}`,
                  background: c.background || undefined,
                  pointerEvents: 'none',
                }}
              />
            );
          case 'panel':
            // The canvas paints the container background, border and title.
            // Repainting an HTML box here hides the title and contained axes.
            return null;
          case 'switch':
            return <SwitchControl key={c.handle} c={c} box={box} onAction={onAction} />;
          case 'togglebutton':
            const togglePending = pendingActionHandle === c.handle;
            return (
              <button
                key={c.handle}
                {...common}
                style={{
                  ...box,
                  ...buttonLabelPlacement(c),
                  ...buttonIconBackground(c),
                  cursor: togglePending ? 'progress' : undefined,
                }}
                aria-pressed={c.value >= c.max}
                className={`figure-uicontrol${
                  c.value >= c.max ? ' figure-uicontrol--pressed' : ''
                }`}
                onPointerDown={(e) => {
                  e.preventDefault();
                  sendButtonAction(c, c.value >= c.max ? c.min : c.max, c.text);
                }}
                onKeyDown={(e) => {
                  if (e.key === 'Enter' || e.key === ' ') {
                    e.preventDefault();
                    sendButtonAction(c, c.value >= c.max ? c.min : c.max, c.text);
                  }
                }}
              >
                {togglePending ? `${c.text}…` : c.text}
              </button>
            );
          case 'pushbutton':
            const pushPending = pendingActionHandle === c.handle;
            return (
              <button
                key={c.handle}
                {...common}
                style={{
                  ...box,
                  ...buttonLabelPlacement(c),
                  ...buttonIconBackground(c),
                  cursor: pushPending ? 'progress' : undefined,
                }}
                onPointerDown={(e) => {
                  e.preventDefault();
                  sendButtonAction(c, c.value, c.text);
                }}
                onKeyDown={(e) => {
                  if (e.key === 'Enter' || e.key === ' ') {
                    e.preventDefault();
                    sendButtonAction(c, c.value, c.text);
                  }
                }}
              >
                {pushPending ? `${c.text}…` : c.text}
              </button>
            );
          case 'html':
            // uihtml is drawn by an iframe owned by uihtmlHost, outside React: moving an
            // element in the DOM reloads an iframe, and this list reorders with the
            // figure's children. The default case would also cover it with a button
            // carrying the label meant for the export raster.
            return null;
          default:
            return (
              <button key={c.handle} {...common} onClick={() => onAction(c, c.value, c.text)}>
                {c.text}
              </button>
            );
        }
      })}
      {ctx ? (
        <ContextMenuPopup
          items={ctx.items}
          x={ctx.x}
          y={ctx.y}
          onSelect={onMenuSelect}
          onClose={() => setCtx(null)}
        />
      ) : null}
    </div>
  );
}
//=============================================================================
export const FigureControls = memo(FigureControlsImpl);
//=============================================================================
// HorizontalAlignment of a text / edit uicontrol as CSS
function flexAlign(align: string | undefined): CSSProperties['justifyContent'] {
  return align === 'left' ? 'flex-start' : align === 'right' ? 'flex-end' : 'center';
}
function textAlign(align: string | undefined): CSSProperties['textAlign'] {
  return align === 'left' ? 'left' : align === 'right' ? 'right' : 'center';
}
//=============================================================================
