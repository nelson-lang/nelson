//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import {
  memo,
  useEffect,
  useLayoutEffect,
  useRef,
  useState,
  type CSSProperties,
  type HTMLAttributes,
} from 'react';
import type { MenuNode, TreeNode, UIControl } from '../rpc/types';
import { canonicalFigureFontFamily } from '../figureFonts';
import { ContextMenuPopup } from './FigureMenuBar';
import { buttonIconUrl } from './buttonIcon';
import { buttonLabelPlacement } from './buttonLabelPlacement';
import { ControlText } from './controlMath';
import { controlToSvg } from './figureSvg';
import { TABLE_CHECK_BOX_SIZE, tableCheckBoxOffset, tableCheckBoxSvg } from './tableCheckBox';
import { FigureRangeInput, FigureSliderControl } from './FigureSliderControl';
import { flushValueChanging, valueChanging } from './uiValueChanging';
import {
  controlClipPath,
  scrollBarLayout,
  scrollBarsAtRest,
  scrollBarsSvg,
  scrollTargetAt,
  scrolledLocation,
  type ScrollRect,
} from './figureScroll';
//=============================================================================
type ContextState = { items: MenuNode[]; x: number; y: number };
function TreeNodes({
  nodes,
  selected,
  onSelect,
  onToggle,
  onCheck,
  onRename,
}: {
  nodes: TreeNode[];
  selected: number | null;
  onSelect: (handle: number) => void;
  onToggle: (handle: number, expanded: boolean) => void;
  // checkbox tree only: the user checked or unchecked the box of a node
  onCheck?: (handle: number, checked: boolean) => void;
  // Editable tree only: the user typed a new text for a node
  onRename?: (handle: number, text: string) => void;
}): JSX.Element {
  const checkBox = (n: TreeNode): JSX.Element | null =>
    onCheck && n.handle != null ? (
      <input
        type="checkbox"
        aria-label={n.text}
        checked={n.checked === true}
        ref={(el) => {
          if (el) el.indeterminate = n.checked === 'mixed';
        }}
        style={{ margin: '0 2px 0 0', verticalAlign: 'middle' }}
        onClick={(e) => e.stopPropagation()}
        onChange={(e) => onCheck(n.handle as number, e.target.checked)}
      />
    ) : null;
  const label = (n: TreeNode): JSX.Element => (
    <TreeNodeLabel node={n} selected={selected} onSelect={onSelect} onRename={onRename} />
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
              <summary style={{ cursor: 'pointer' }}>
                {checkBox(n)}
                {label(n)}
              </summary>
              <TreeNodes
                nodes={n.children}
                selected={selected}
                onSelect={onSelect}
                onToggle={onToggle}
                onCheck={onCheck}
                onRename={onRename}
              />
            </details>
          ) : (
            <>
              {checkBox(n)}
              {label(n)}
            </>
          )}
        </li>
      ))}
    </ul>
  );
}
//=============================================================================
// The text of a tree node; in an Editable tree a double-click opens it for typing,
// Enter (or leaving the box) keeps the new text and Escape drops it.
function TreeNodeLabel({
  node,
  selected,
  onSelect,
  onRename,
}: {
  node: TreeNode;
  selected: number | null;
  onSelect: (handle: number) => void;
  onRename?: (handle: number, text: string) => void;
}): JSX.Element {
  const [editing, setEditing] = useState(false);
  const handle = node.handle;
  if (editing && onRename && handle != null) {
    const finish = (text: string | null) => {
      setEditing(false);
      if (text !== null && text !== node.text) onRename(handle, text);
    };
    return (
      <input
        aria-label={node.text}
        defaultValue={node.text}
        autoFocus
        style={{ font: 'inherit', padding: '0 3px', width: '70%' }}
        onClick={(e) => e.stopPropagation()}
        onKeyDown={(e) => {
          e.stopPropagation();
          if (e.key === 'Enter') finish(e.currentTarget.value);
          else if (e.key === 'Escape') finish(null);
        }}
        onBlur={(e) => finish(e.currentTarget.value)}
      />
    );
  }
  return (
    <span
      style={{
        cursor: 'pointer',
        padding: '0 4px',
        borderRadius: 2,
        background: handle != null && handle === selected ? '#cde3ff' : 'transparent',
      }}
      onClick={(e) => {
        e.stopPropagation();
        if (handle != null) onSelect(handle);
      }}
      onDoubleClick={(e) => {
        if (!onRename || handle == null) return;
        e.preventDefault();
        e.stopPropagation();
        setEditing(true);
      }}
    >
      {node.text}
    </span>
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
        onCheck={
          c.data?.checkbox
            ? (handle, checked) => onAction(c, checked ? 2 : -2, String(handle))
            : undefined
        }
        onRename={
          c.data?.editableNodes && c.enabled
            ? (handle, text) => onAction(c, 3, JSON.stringify({ node: handle, text }))
            : undefined
        }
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
//=============================================================================
// uiimage ScaleMethod as CSS object-fit
const IMAGE_FIT: Record<string, CSSProperties['objectFit']> = {
  fit: 'contain',
  fill: 'cover',
  none: 'none',
  scaledown: 'scale-down',
  scaleup: 'contain',
  stretch: 'fill',
};
//=============================================================================
// Opens the URL of a uiimage / uihyperlink in a new browser tab.
function openControlUrl(url: string | undefined): void {
  if (url) window.open(url, '_blank', 'noopener');
}
//=============================================================================
function ImageControl({
  c,
  box,
  onAction,
}: {
  c: UIControl;
  box: CSSProperties;
  onAction: ActionHandler;
}): JSX.Element {
  const src = c.data?.src || buttonIconUrl(c.icon) || '';
  const x = c.hAlign === 'left' ? 'left' : c.hAlign === 'right' ? 'right' : 'center';
  const y = c.vAlign === 'top' ? 'top' : c.vAlign === 'bottom' ? 'bottom' : 'center';
  return (
    <div
      title={c.tooltip || undefined}
      style={{ ...box, cursor: c.data?.url ? 'pointer' : undefined }}
      onClick={() => {
        if (!c.enabled) return;
        openControlUrl(c.data?.url);
        onAction(c, 0, '');
      }}
    >
      {src ? (
        <img
          src={src}
          alt={c.text}
          draggable={false}
          style={{
            display: 'block',
            width: '100%',
            height: '100%',
            objectFit: IMAGE_FIT[c.data?.scaleMethod ?? 'fit'] ?? 'contain',
            objectPosition: `${x} ${y}`,
            opacity: c.enabled ? 1 : 0.5,
          }}
        />
      ) : null}
    </div>
  );
}
//=============================================================================
function HyperlinkControl({
  c,
  box,
  onAction,
}: {
  c: UIControl;
  box: CSSProperties;
  onAction: ActionHandler;
}): JSX.Element {
  return (
    <div
      title={c.tooltip || undefined}
      style={{
        ...box,
        display: 'flex',
        alignItems:
          c.vAlign === 'top' ? 'flex-start' : c.vAlign === 'bottom' ? 'flex-end' : 'center',
        justifyContent: flexAlign(c.hAlign),
        textAlign: textAlign(c.hAlign),
        whiteSpace: c.data?.wordWrap ? 'normal' : 'nowrap',
        overflow: 'hidden',
        cursor: c.enabled ? 'pointer' : 'default',
        opacity: c.enabled ? 1 : 0.5,
      }}
      onClick={() => {
        if (!c.enabled) return;
        openControlUrl(c.data?.url);
        onAction(c, 0, '');
      }}
    >
      <span style={{ textDecoration: 'underline' }}>{c.text}</span>
    </div>
  );
}
//=============================================================================
// 'rgb(r,g,b)' as '#rrggbb', the format of an <input type="color">
function cssColorToHex(css: string): string {
  const m = /rgb\((\d+),(\d+),(\d+)\)/.exec(css.replace(/\s+/g, ''));
  if (!m) return '#000000';
  return (
    '#' +
    [m[1], m[2], m[3]].map((v) => Math.min(255, Number(v)).toString(16).padStart(2, '0')).join('')
  );
}
//=============================================================================
function cssPixels(value: string): number {
  return parseFloat(value) || 0;
}
//=============================================================================
// Room a number box keeps right of its text for its spin buttons, shown or not. Engines
// differ, so it is measured: the scroll width of a number box over a text box, same text.
const spinRoomByFont = new Map<string, number>();
function spinButtonRoom(style: CSSStyleDeclaration): number {
  const font = `${style.fontStyle} ${style.fontWeight} ${style.fontSize} ${style.fontFamily}`;
  const known = spinRoomByFont.get(font);
  if (known !== undefined) return known;
  const scrollWidth = (type: string) => {
    const probe = document.createElement('input');
    probe.type = type;
    probe.value = '8'.repeat(40);
    probe.style.cssText = 'position:absolute;left:0;top:0;width:40px;visibility:hidden';
    probe.style.font = font;
    document.body.appendChild(probe);
    const width = probe.scrollWidth;
    probe.remove();
    return width;
  };
  const room = Math.max(0, scrollWidth('number') - scrollWidth('text'));
  spinRoomByFont.set(font, room);
  return room;
}
//=============================================================================
// uispinner (a number box with its spin buttons) and numeric uieditfield (a text box, no
// steppers). Out of focus, the text printed by ValueDisplayFormat lies over the box; in focus,
// the box holds the full Value. Nothing is sent while the entry is unchanged, so the display
// rounding never reaches Value.
function NumericFieldControl({
  c,
  box,
  onAction,
}: {
  c: UIControl;
  box: CSSProperties;
  onAction: ActionHandler;
}): JSX.Element {
  const [editing, setEditing] = useState(false);
  const editText = c.data?.editText ?? c.text;
  // the entry when the box took the focus, then the last one sent
  const start = useRef(editText);
  const field = useRef<HTMLInputElement>(null);
  const steppers = c.style === 'spinner';
  // the displayed text lies in the text area of the box, left of the spin buttons if any
  const [inset, setInset] = useState({ left: 4, right: 4 });
  useLayoutEffect(() => {
    const element = field.current;
    if (!element) return;
    const style = getComputedStyle(element);
    const left = cssPixels(style.paddingLeft) + cssPixels(style.borderLeftWidth);
    const right =
      cssPixels(style.paddingRight) +
      cssPixels(style.borderRightWidth) +
      (steppers ? spinButtonRoom(style) : 0);
    setInset((last) => (last.left === left && last.right === right ? last : { left, right }));
  }, [steppers, c.fontSize, c.fontFamily, c.w, c.h]);
  const commit = (text: string) => {
    flushValueChanging(c.handle);
    if (text === start.current) return;
    start.current = text;
    onAction(c, 0, text);
  };
  const align = c.hAlign || 'right';
  return (
    <>
      <input
        ref={field}
        data-control-handle={c.handle}
        title={c.tooltip || undefined}
        disabled={!c.enabled}
        tabIndex={c.inactive ? -1 : undefined}
        className="figure-uicontrol"
        style={{ ...box, textAlign: textAlign(align), color: editing ? box.color : 'transparent' }}
        type={steppers ? 'number' : 'text'}
        inputMode={steppers ? undefined : 'decimal'}
        readOnly={c.readOnly}
        defaultValue={editText}
        placeholder={c.data?.placeholder}
        min={steppers && Number.isFinite(c.min) ? c.min : undefined}
        max={steppers && Number.isFinite(c.max) ? c.max : undefined}
        onFocus={(e) => {
          e.currentTarget.value = editText;
          start.current = editText;
          setEditing(true);
        }}
        onChange={(e) => {
          const live = Number(e.target.value);
          if (e.target.value.trim() !== '' && Number.isFinite(live)) {
            valueChanging(c, live, onAction);
          }
        }}
        onBlur={(e) => {
          setEditing(false);
          commit(e.target.value);
        }}
        onKeyDown={(e) => {
          if (e.key === 'Enter') commit(e.currentTarget.value);
        }}
      />
      {editing ? null : (
        <span
          aria-hidden
          className="figure-uicontrol figure-uicontrol--label"
          style={{
            ...box,
            background: 'transparent',
            color: c.enabled ? box.color : 'GrayText',
            pointerEvents: 'none',
            display: 'flex',
            alignItems: 'center',
            justifyContent: flexAlign(align),
            paddingLeft: inset.left,
            paddingRight: inset.right,
            overflow: 'hidden',
            whiteSpace: 'pre',
          }}
        >
          {c.text}
        </span>
      )}
    </>
  );
}
//=============================================================================
// uicolorpicker: a swatch over a native color input. The value is sent once the
// picker commits it ('change'), not while it is dragged.
function ColorPickerControl({
  c,
  box,
  onAction,
}: {
  c: UIControl;
  box: CSSProperties;
  onAction: ActionHandler;
}): JSX.Element {
  const input = useRef<HTMLInputElement>(null);
  const latest = useRef({ c, onAction });
  latest.current = { c, onAction };
  useEffect(() => {
    const element = input.current;
    if (!element) return undefined;
    const commit = () => latest.current.onAction(latest.current.c, 0, element.value);
    element.addEventListener('change', commit);
    return () => element.removeEventListener('change', commit);
  }, []);
  useEffect(() => {
    if (input.current) input.current.value = cssColorToHex(c.text);
  }, [c.text]);
  const iconUrl = buttonIconUrl(c.icon);
  const side = Math.max(0, c.h - 4);
  return (
    <label
      title={c.tooltip || undefined}
      style={{
        ...box,
        border: '1px solid rgb(125,125,125)',
        borderRadius: 3,
        cursor: c.enabled ? 'pointer' : 'default',
        opacity: c.enabled ? 1 : 0.5,
      }}
    >
      {iconUrl ? (
        <img
          src={iconUrl}
          alt=""
          draggable={false}
          style={{ position: 'absolute', left: 2, top: 2, width: side, height: side }}
        />
      ) : (
        <span
          style={{
            position: 'absolute',
            left: 2,
            top: 2,
            width: side,
            height: side,
            background: c.text,
            border: '1px solid rgb(125,125,125)',
            boxSizing: 'border-box',
          }}
        />
      )}
      <svg
        width="6"
        height="3"
        style={{ position: 'absolute', left: c.w - 11, top: c.h / 2 - 2.5 }}
        aria-hidden="true"
      >
        <path d="M0 0h6l-3 3z" fill="rgb(97,97,97)" />
      </svg>
      <input
        ref={input}
        type="color"
        defaultValue={cssColorToHex(c.text)}
        disabled={!c.enabled}
        style={{
          position: 'absolute',
          left: 0,
          top: 0,
          width: '100%',
          height: '100%',
          opacity: 0,
          cursor: c.enabled ? 'pointer' : 'default',
        }}
      />
    </label>
  );
}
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
  // the value under the pointer while it is down: ValueChangingFcn; the release settles it
  const [live, setLive] = useState<number | null>(null);
  // the released value shows until the engine sends it back
  useEffect(() => setLive(null), [c.value]);
  const follow = (next: number) => {
    setLive(next);
    valueChanging(c, next, onAction);
  };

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
        follow(valueFromEvent(e));
      }}
      onPointerMove={(e) => {
        if (dragging.current) follow(valueFromEvent(e));
      }}
      onPointerUp={(e) => {
        if (!dragging.current) return;
        dragging.current = false;
        e.currentTarget.releasePointerCapture(e.pointerId);
        const settled = valueFromEvent(e);
        setLive(settled);
        flushValueChanging(c.handle);
        onAction(c, settled, c.text);
      }}
      // Reuse the exact SVG face the export draws (ticks, labels, pointer), in
      // local coordinates.
      dangerouslySetInnerHTML={{
        __html: controlToSvg({ ...c, value: live ?? c.value, x: 0, y: 0 }),
      }}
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
  const checks = c.data?.checks ?? [];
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
    fontFamily: 'Liberation Sans, sans-serif',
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
  // ColumnSortable: a click on a header sorts the rows by its column, then reverses them.
  const sortable = c.data?.sortable ?? [];
  const sortColumn = c.data?.sortColumn ?? -1;
  const sortArrow = c.data?.sortAscending === false ? '\u25BC' : '\u25B2';
  const headerSort = (i: number): HTMLAttributes<HTMLDivElement> =>
    c.enabled && sortable[i] ? { onClick: () => onAction(c, 0, JSON.stringify({ sort: i })) } : {};
  // ColumnRearrangeable: a header dropped on another one moves its column there.
  const rearrangeable = (c.data?.rearrangeable ?? false) && c.enabled;
  const order = c.data?.columnOrder ?? [];
  const dragged = useRef<number | null>(null);
  const headerDrag = (i: number): HTMLAttributes<HTMLDivElement> =>
    rearrangeable && i < order.length
      ? {
          draggable: true,
          onDragStart: (e) => {
            dragged.current = i;
            if (e.dataTransfer) {
              e.dataTransfer.effectAllowed = 'move';
              // some engines only start a drag that carries data
              e.dataTransfer.setData('text/plain', String(i));
            }
          },
          onDragOver: (e) => {
            if (dragged.current !== null) e.preventDefault();
          },
          onDrop: (e) => {
            e.preventDefault();
            const from = dragged.current;
            dragged.current = null;
            if (from !== null && from !== i) {
              onAction(c, 0, JSON.stringify({ rearrange: [from, i] }));
            }
          },
          onDragEnd: () => {
            dragged.current = null;
          },
        }
      : {};
  return (
    <div
      key={c.handle}
      title={c.tooltip || undefined}
      className="figure-uicontrol"
      role="grid"
      // focusable, so its KeyPressFcn gets the keys typed while it holds the focus
      tabIndex={c.enabled ? 0 : -1}
      data-control-handle={c.handle}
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
              key={order[i] ?? i}
              role="columnheader"
              {...headerDrag(i)}
              {...headerSort(i)}
              style={{
                ...columnStyle(i),
                ...headerFont,
                display: 'flex',
                alignItems: 'center',
                background: headerColor,
                cursor:
                  rearrangeable && i < order.length ? 'grab' : sortable[i] ? 'pointer' : undefined,
              }}
            >
              {h}
              {i === sortColumn && (
                <span
                  aria-hidden="true"
                  style={{ marginLeft: 'auto', paddingLeft: 4, fontSize: 8 }}
                >
                  {sortArrow}
                </span>
              )}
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
                fontFamily: look.fontFamily
                  ? canonicalFigureFontFamily(look.fontFamily)
                  : undefined,
                justifyContent: justify[look.align] ?? 'flex-start',
                textAlign: look.align === 'center' || look.align === 'right' ? look.align : 'left',
              }),
            };
            // keyed by Data column, so a moved column keeps its own edit box
            const cellKey = order[ci] ?? ci;
            const checkState = checks[ri]?.[ci] ?? -1;
            if (checkState >= 0) {
              // a logical value: a click in an editable column sends the other value
              const offset = tableCheckBoxOffset(
                (framed(ci) ? widths[ci] - 1 : widths[ci]) - Number(!framed(ci)),
                rowHeight - 1
              );
              const checked = checkState === 1;
              const canEdit = Boolean(editable[ci]) && c.enabled;
              return (
                <div
                  key={cellKey}
                  role="gridcell"
                  aria-checked={checked}
                  style={{ ...style, padding: 0, position: 'relative' }}
                  onClick={canEdit ? () => sendEdit(ri, ci, checked ? 'false' : 'true') : undefined}
                >
                  <svg
                    width={TABLE_CHECK_BOX_SIZE}
                    height={TABLE_CHECK_BOX_SIZE}
                    style={{
                      position: 'absolute',
                      left: offset.left,
                      top: offset.top,
                      cursor: canEdit ? 'pointer' : undefined,
                    }}
                    dangerouslySetInnerHTML={{
                      __html: tableCheckBoxSvg(0, 0, checked, Boolean(editable[ci])),
                    }}
                  />
                </div>
              );
            }
            return editable[ci] ? (
              <div key={cellKey} role="gridcell" style={{ ...style, padding: 0 }}>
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
              <div key={cellKey} role="gridcell" style={style}>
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
// Scroll bars of a scrollable container, over the edges of its viewport. The bars are
// drawn as in a picture of the figure; dragging a thumb or pressing an arrow scrolls.
// Scrolled away from its rest location, the container shows only the empty place of
// its bars until the pointer comes over it.
function ScrollbarsControl({
  c,
  box,
  onAction,
}: {
  c: UIControl;
  box: CSSProperties;
  onAction: ActionHandler;
}): JSX.Element | null {
  const state = c.data?.scroll;
  const drag = useRef<{ axis: 'x' | 'y'; start: number; x: number; y: number } | null>(null);
  const [hovered, setHovered] = useState(false);
  if (!state) return null;
  const layout = scrollBarLayout(state, c.w, c.h);
  const revealed = hovered || drag.current !== null || scrollBarsAtRest(state);
  const send = (x: number, y: number) => {
    if (x !== state.x || y !== state.y) onAction(c, 0, JSON.stringify({ scroll: [x, y] }));
  };
  // a press on an arrow moves the content by one step of 16 pixels
  const step = (dx: number, dy: number) => () => send(...scrolledLocation(state, dx, dy));
  const startDrag = (axis: 'x' | 'y') => (event: React.PointerEvent<HTMLDivElement>) => {
    event.preventDefault();
    event.currentTarget.setPointerCapture?.(event.pointerId);
    drag.current = {
      axis,
      start: axis === 'x' ? event.clientX : event.clientY,
      x: state.x,
      y: state.y,
    };
  };
  const moveDrag = (event: React.PointerEvent<HTMLDivElement>) => {
    const current = drag.current;
    if (!current) return;
    const vertical = current.axis === 'y';
    const bar = vertical ? layout.vertical : layout.horizontal;
    if (!bar || bar.travel <= 0) return;
    const range = vertical ? state.maxY - state.minY : state.maxX - 1;
    const moved =
      (((vertical ? event.clientY : event.clientX) - current.start) * range) / bar.travel;
    send(
      ...scrolledLocation(
        { ...state, x: current.x, y: current.y },
        vertical ? 0 : moved,
        vertical ? moved : 0
      )
    );
  };
  const endDrag = () => {
    drag.current = null;
  };
  // a rectangle of the bars, its position taken from `origin` (a track holds its buttons)
  const hit = (r: ScrollRect, origin: ScrollRect = { x: 0, y: 0, w: 0, h: 0 }): CSSProperties => ({
    position: 'absolute',
    left: r.x - origin.x,
    top: r.y - origin.y,
    width: r.w,
    height: r.h,
    pointerEvents: 'auto',
  });
  // the pointer over a track shows the bars
  const track = (r: ScrollRect, children: JSX.Element) => (
    <div
      style={hit(r)}
      onPointerEnter={() => setHovered(true)}
      onPointerLeave={() => setHovered(false)}
    >
      {revealed && children}
    </div>
  );
  const thumb = (
    r: ScrollRect,
    origin: ScrollRect,
    axis: 'x' | 'y',
    label: string,
    value: number
  ) => (
    <div
      role="scrollbar"
      aria-label={label}
      aria-orientation={axis === 'y' ? 'vertical' : 'horizontal'}
      aria-valuenow={value}
      style={hit(r, origin)}
      onPointerDown={startDrag(axis)}
      onPointerMove={moveDrag}
      onPointerUp={endDrag}
      onPointerCancel={endDrag}
    />
  );
  return (
    <div
      className="figure-uicontrol figure-uicontrol--scrollbars"
      data-control-handle={c.handle}
      style={{ ...box, background: undefined, pointerEvents: 'none' }}
    >
      <svg
        width={c.w}
        height={c.h}
        style={{ position: 'absolute', left: 0, top: 0, overflow: 'visible' }}
        dangerouslySetInnerHTML={{ __html: scrollBarsSvg(c, 0, 0, revealed) }}
      />
      {layout.vertical &&
        track(
          layout.vertical.track,
          <>
            <div
              style={hit(layout.vertical.back, layout.vertical.track)}
              onPointerDown={step(0, -16)}
            />
            <div
              style={hit(layout.vertical.forward, layout.vertical.track)}
              onPointerDown={step(0, 16)}
            />
            {thumb(layout.vertical.thumb, layout.vertical.track, 'y', 'vertical scroll', state.y)}
          </>
        )}
      {layout.horizontal &&
        track(
          layout.horizontal.track,
          <>
            <div
              style={hit(layout.horizontal.back, layout.horizontal.track)}
              onPointerDown={step(-16, 0)}
            />
            <div
              style={hit(layout.horizontal.forward, layout.horizontal.track)}
              onPointerDown={step(16, 0)}
            />
            {thumb(
              layout.horizontal.thumb,
              layout.horizontal.track,
              'x',
              'horizontal scroll',
              state.x
            )}
          </>
        )}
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
  // One SVG face for the three styles, the same as the figure export: the live control has the
  // reference geometry and stays a real accessible element.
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
//=============================================================================
// Real HTML widgets laid out over the canvas at the coordinates the engine reports.
// Other render backends blit a snapshot of the Qt widget into the picture, which
// cannot be clicked. A DOM element has focus, keyboard and accessibility like the
// rest of the desktop.
function FigureControlsImpl({
  controls,
  onAction,
  onMenuSelect,
  onContextMenuOpen,
  theme,
}: {
  controls: UIControl[];
  // figure Theme: a dark figure gets dark native chrome (popup lists, scroll bars)
  theme?: string;
  // value/text as the user left them; the engine stores them and runs Callback.
  onAction: (control: UIControl, value: number, text: string) => void;
  // a uicontextmenu item was chosen: run its MenuSelectedFcn by handle.
  onMenuSelect: (handle: number) => void;
  // a uicontextmenu opens on a control: run its ContextMenuOpeningFcn.
  onContextMenuOpen?: (menuHandle: number, controlHandle: number) => void;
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
        if (c.contextMenuHandle != null) onContextMenuOpen?.(c.contextMenuHandle, c.handle);
        return;
      }
    }
  };
  // The wheel scrolls the innermost scrollable container under the pointer. A native
  // listener, as a passive React one cannot keep the page from scrolling.
  const overlay = useRef<HTMLDivElement>(null);
  const latest = useRef({ controls, onAction });
  latest.current = { controls, onAction };
  useEffect(() => {
    const element = overlay.current;
    if (!element) return undefined;
    const wheel = (event: WheelEvent) => {
      const rect = element.getBoundingClientRect();
      const target = scrollTargetAt(
        latest.current.controls,
        event.clientX - rect.left,
        event.clientY - rect.top
      );
      const state = target?.data?.scroll;
      if (!target || !state || target.w <= 0 || target.h <= 0) return;
      const unit = event.deltaMode === 1 ? 16 : event.deltaMode === 2 ? target.h : 1;
      const dx = (event.shiftKey ? event.deltaY : event.deltaX) * unit;
      const dy = event.shiftKey ? 0 : event.deltaY * unit;
      const [x, y] = scrolledLocation(
        state,
        (dx * state.viewWidth) / target.w,
        (dy * state.viewHeight) / target.h
      );
      if (x === state.x && y === state.y) return;
      event.preventDefault();
      event.stopPropagation();
      latest.current.onAction(target, 0, JSON.stringify({ scroll: [x, y] }));
    };
    element.addEventListener('wheel', wheel, { passive: false });
    return () => element.removeEventListener('wheel', wheel);
  }, []);
  return (
    <div
      ref={overlay}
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
          fontFamily: c.fontFamily ? canonicalFigureFontFamily(c.fontFamily) : undefined,
          fontWeight: c.bold ? 'bold' : undefined,
          fontStyle: c.italic ? 'italic' : undefined,
          background: c.background || undefined,
          color: c.foreground || undefined,
          boxSizing: 'border-box',
          // Enable === 'inactive': keep the normal (non-greyed) look but ignore
          // pointer input, so the control is visible yet not clickable/editable.
          pointerEvents: c.inactive ? 'none' : 'auto',
          // the part out of the viewport of a scrollable container is not shown
          clipPath: controlClipPath(c.clipInset),
        };
        const common = {
          'data-control-handle': c.handle,
          title: c.tooltip || undefined,
          disabled: !c.enabled,
          // Enable 'inactive' leaves the control out of the tab order too
          tabIndex: c.inactive ? -1 : undefined,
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
                  // the text of a uicontrol sits at the top, a uilabel follows its
                  // VerticalAlignment; repeated spaces are kept, and a uilabel with
                  // WordWrap 'off' keeps each line whole
                  alignItems:
                    c.vAlign === 'center'
                      ? 'center'
                      : c.vAlign === 'bottom'
                        ? 'flex-end'
                        : 'flex-start',
                  whiteSpace: c.data?.wordWrap === false ? 'pre' : 'pre-wrap',
                  justifyContent: flexAlign(c.hAlign),
                  textAlign: textAlign(c.hAlign),
                }}
                className="figure-uicontrol figure-uicontrol--label"
              >
                <ControlText text={c.text} interpreter={c.data?.interpreter} />
              </span>
            );
          case 'edit':
            return (
              <input
                key={c.handle}
                {...common}
                style={{ ...box, textAlign: textAlign(c.hAlign) }}
                type="text"
                readOnly={c.readOnly}
                defaultValue={c.text}
                placeholder={c.data?.placeholder}
                onChange={(e) => valueChanging(c, e.target.value, onAction)}
                onBlur={(e) => {
                  flushValueChanging(c.handle);
                  onAction(c, c.value, e.target.value);
                }}
                onKeyDown={(e) => {
                  if (e.key !== 'Enter') return;
                  flushValueChanging(c.handle);
                  onAction(c, c.value, e.currentTarget.value);
                }}
              />
            );
          case 'spinner':
          case 'numeric':
            return <NumericFieldControl key={c.handle} c={c} box={box} onAction={onAction} />;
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
                <span style={{ whiteSpace: c.data?.wordWrap ? 'pre-wrap' : 'pre' }}>
                  <ControlText text={c.text} interpreter={c.data?.interpreter} />
                </span>
              </label>
            );
          case 'slider':
            if (c.data?.major && !c.data.range) {
              return (
                <FigureSliderControl key={c.handle} control={c} box={box} onAction={onAction} />
              );
            }
            return (
              <FigureRangeInput
                key={c.handle}
                {...common}
                control={c}
                onAction={onAction}
                min={c.min}
                max={c.max}
                step={c.data?.sliderStep ? 'any' : (c.max - c.min) / 100 || 1}
                defaultValue={c.value}
                onKeyDown={(e) => {
                  const next = sliderKeyValue(c, Number(e.currentTarget.value), e.key);
                  if (next === null) return;
                  e.preventDefault();
                  e.currentTarget.value = String(next);
                  onAction(c, next, c.text);
                }}
              />
            );
          case 'popupmenu':
            if (c.data?.placeholder && (c.items?.length ?? 0) === 0) {
              // a drop-down without items shows its placeholder
              return (
                <select key={c.handle} {...common} value="0" onChange={() => undefined}>
                  <option value="0" disabled>
                    {c.data.placeholder}
                  </option>
                </select>
              );
            }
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
                ref={(el) => scrollListboxTop(el, c.data?.listboxTop ?? 1, c.items?.length ?? 0)}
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
            // an empty date shows its placeholder until the field is focused
            return (
              <input
                key={c.handle}
                {...common}
                type={c.text || !c.data?.placeholder ? 'date' : 'text'}
                defaultValue={c.text}
                placeholder={c.data?.placeholder}
                onFocus={(e) => {
                  e.currentTarget.type = 'date';
                }}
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
          case 'image':
            return <ImageControl key={c.handle} c={c} box={box} onAction={onAction} />;
          case 'hyperlink':
            return <HyperlinkControl key={c.handle} c={c} box={box} onAction={onAction} />;
          case 'colorpicker':
            return <ColorPickerControl key={c.handle} c={c} box={box} onAction={onAction} />;
          case 'knob':
            return <KnobControl key={c.handle} c={c} box={box} onAction={onAction} />;
          case 'gauge':
            return <GaugeControl key={c.handle} c={c} box={box} />;
          case 'table':
            return <TableControl key={c.handle} c={c} box={box} onAction={onAction} />;
          case 'tree':
            return <TreeControl key={c.handle} c={c} box={box} onAction={onAction} />;
          case 'scrollbars':
            return (
              <ScrollbarsControl key={`scroll-${c.handle}`} c={c} box={box} onAction={onAction} />
            );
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
                {togglePending ? (
                  `${c.text}…`
                ) : (
                  <ControlText text={c.text} interpreter={c.data?.interpreter} />
                )}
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
                {pushPending ? (
                  `${c.text}…`
                ) : (
                  <ControlText text={c.text} interpreter={c.data?.interpreter} />
                )}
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
//=============================================================================
// Value after a key on a uicontrol slider: an arrow moves by SliderStep(1) of the range,
// Page Up / Page Down by SliderStep(2), Home / End to Min / Max. null leaves the key to
// the browser.
export function sliderKeyValue(c: UIControl, value: number, key: string): number | null {
  const steps = c.data?.sliderStep;
  if (!steps) return null;
  const span = c.max - c.min;
  let next: number;
  switch (key) {
    case 'ArrowUp':
    case 'ArrowRight':
      next = value + steps[0] * span;
      break;
    case 'ArrowDown':
    case 'ArrowLeft':
      next = value - steps[0] * span;
      break;
    case 'PageUp':
      next = value + steps[1] * span;
      break;
    case 'PageDown':
      next = value - steps[1] * span;
      break;
    case 'Home':
      next = c.min;
      break;
    case 'End':
      next = c.max;
      break;
    default:
      return null;
  }
  return Math.max(c.min, Math.min(c.max, next));
}
//=============================================================================
// Scrolls a listbox so that item 'top' (1-based) is the first one shown, once per new value.
function scrollListboxTop(el: HTMLSelectElement | null, top: number, count: number): void {
  if (!el || count < 1 || el.dataset.listboxTop === String(top)) return;
  el.dataset.listboxTop = String(top);
  el.scrollTop = ((Math.min(top, count) - 1) * el.scrollHeight) / count;
}
//=============================================================================
