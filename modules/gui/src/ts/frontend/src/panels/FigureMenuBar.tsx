//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useLayoutEffect, useRef, useState, type CSSProperties } from 'react';
import { createPortal } from 'react-dom';
import type { MenuNode } from '../rpc/types';
import { DesktopIcon } from '../components/DesktopIcon';
import { isMacPlatform } from '../desktop/platform';
import { acceleratorLabel, menuDisplayText } from './figureDefaultMenus';
//=============================================================================
// The figure's uimenu bar. Top-level menus open a dropdown of their children;
// leaf items send their handle so the engine runs their MenuSelectedFcn. The
// same descriptor drives arbitrarily nested submenus.
function MenuItems({
  items,
  onSelect,
  toLeft = false,
  scrolls = false,
}: {
  items: MenuNode[];
  onSelect: (handle: number) => void;
  // a submenu opened to the left of its item: its own submenus keep that side
  toLeft?: boolean;
  // a menu that scrolls would cut its submenus: they are placed out of its box
  scrolls?: boolean;
}): JSX.Element {
  return (
    <ul
      style={{
        listStyle: 'none',
        margin: 0,
        padding: '4px 0',
        minWidth: 160,
        background: 'var(--bg-elev, #fff)',
        color: 'var(--fg, #1f1f1f)',
        border: '1px solid var(--border, #b0b0b0)',
        boxShadow: '0 2px 8px rgba(0,0,0,0.25)',
      }}
    >
      {items.map((it, i) => (
        <MenuItem
          key={it.handle ?? i}
          item={it}
          onSelect={onSelect}
          menuToLeft={toLeft}
          menuScrolls={scrolls}
        />
      ))}
    </ul>
  );
}
//=============================================================================
// One entry of a menu, with its submenu beside it while it is hovered.
function MenuItem({
  item: it,
  onSelect,
  menuToLeft,
  menuScrolls,
}: {
  item: MenuNode;
  onSelect: (handle: number) => void;
  menuToLeft: boolean;
  menuScrolls: boolean;
}): JSX.Element {
  const hasChildren = !!it.children && it.children.length > 0;
  const row = useRef<HTMLLIElement>(null);
  const submenu = useRef<HTMLDivElement>(null);
  const [place, setPlace] = useState(SUBMENU_BESIDE);
  // the corner of the submenu when it is a fixed box, out of a menu that scrolls
  const [corner, setCorner] = useState<Corner | null>(null);
  // a submenu shown near the right or the bottom of its area opens to the left or
  // moves up, so that it stays inside the area
  const fitSubmenu = (): void => {
    const box = submenu.current;
    if (!row.current || !box) return;
    const edges = row.current.getBoundingClientRect();
    // beside the scroll bar of its menu, and from under the separator line of its item
    const right = edges.right + (menuScrolls ? scrollBarWidth(row.current) : 0);
    const item = { left: edges.left, right, top: edges.top + row.current.clientTop };
    const drawn = box.getBoundingClientRect();
    const area = menuArea(row.current);
    const next = submenuPlace(item, drawn.width, wholeHeight(box), area, menuToLeft);
    setPlace((now) =>
      now.top === next.top && now.toLeft === next.toLeft && now.maxHeight === next.maxHeight
        ? now
        : next
    );
    if (!menuScrolls) return;
    // a fixed box is placed from the window or from a panel: where it is drawn tells which
    const wanted = submenuCorner(item, drawn.width, next);
    const left = (corner?.left ?? 0) + wanted.left - drawn.left;
    const top = (corner?.top ?? 0) + wanted.top - drawn.top;
    if (left !== corner?.left || top !== corner?.top) setCorner({ left, top });
  };
  // a submenu that starts to scroll is wider by its scroll bar: it is placed again
  useLayoutEffect(() => {
    if (place.maxHeight !== undefined) fitSubmenu();
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, [place.maxHeight]);
  return (
    <li
      ref={row}
      className="figure-menu-item"
      aria-disabled={it.disabled ? true : undefined}
      style={{
        position: 'relative',
        borderTop: it.separator ? '1px solid var(--border, #e0e0e0)' : undefined,
      }}
      onMouseEnter={hasChildren ? fitSubmenu : undefined}
    >
      <div
        style={{
          position: 'relative',
          padding: '3px 22px 3px 24px',
          whiteSpace: 'nowrap',
          color: it.disabled ? 'var(--fg-dim, #999)' : undefined,
          cursor: it.disabled ? 'default' : 'pointer',
        }}
        onClick={(e) => {
          e.stopPropagation();
          if (it.disabled || hasChildren) return;
          onSelect(it.handle);
        }}
      >
        {it.checked ? (
          <span style={{ position: 'absolute', left: 5 }}>
            <DesktopIcon name="check" size={16} />
          </span>
        ) : null}
        {menuDisplayText(it.text)}
        {it.accelerator && !hasChildren ? (
          <span className="figure-menu-accelerator" style={{ marginLeft: 24, float: 'right' }}>
            {acceleratorLabel(it.accelerator, isMacPlatform())}
          </span>
        ) : null}
        {hasChildren ? (
          <span style={{ position: 'absolute', right: 3 }}>
            <DesktopIcon name="right" size={16} />
          </span>
        ) : null}
      </div>
      {hasChildren ? (
        <div
          ref={submenu}
          className="figure-submenu"
          style={menuScrolls ? fixedSubmenuStyle(place, corner) : submenuStyle(place)}
        >
          <MenuItems
            items={it.children!}
            onSelect={onSelect}
            toLeft={place.toLeft}
            scrolls={place.maxHeight !== undefined}
          />
        </div>
      ) : null}
    </li>
  );
}
//=============================================================================
// A floating context menu (uicontextmenu) at a screen position. A full-viewport
// backdrop closes it on any outside click or another right-click.
export function ContextMenuPopup({
  items,
  x,
  y,
  onSelect,
  onClose,
}: {
  items: MenuNode[];
  x: number;
  y: number;
  onSelect: (handle: number) => void;
  onClose: () => void;
}): JSX.Element {
  // a menu opened near the right or the bottom of the window opens to the left or
  // upwards, so that it stays inside the window; taller than the window, it scrolls
  const box = useRef<HTMLDivElement>(null);
  const [place, setPlace] = useState<MenuPlace>({ left: x, top: y });
  useLayoutEffect(() => {
    const element = box.current;
    if (!element) return;
    const { width } = element.getBoundingClientRect();
    const height = wholeHeight(element);
    setPlace(contextMenuPlace(x, y, width, height, window.innerWidth, window.innerHeight));
    // again once it scrolls: it is wider by its scroll bar
  }, [x, y, items, place.maxHeight]);
  // in the shell, whose styles it takes: a dock panel creates a containing block that
  // would place a fixed popup from its own corner instead of the window's
  const host = document.querySelector('.nelson-shell') ?? document.body;
  return createPortal(
    <div
      // the uicontrol overlay disables pointer events; the popup must take them back
      style={{ position: 'fixed', inset: 0, zIndex: 1000, pointerEvents: 'auto' }}
      onClick={onClose}
      onContextMenu={(e) => {
        e.preventDefault();
        onClose();
      }}
    >
      <div
        ref={box}
        className="figure-menu-root"
        style={{
          position: 'fixed',
          top: place.top,
          left: place.left,
          ...scrollStyle(place.maxHeight),
        }}
        onClick={(e) => e.stopPropagation()}
      >
        <MenuItems
          items={items}
          scrolls={place.maxHeight !== undefined}
          onSelect={(h) => {
            onClose();
            onSelect(h);
          }}
        />
      </div>
    </div>,
    host
  );
}
//=============================================================================
// The menu under a title of the menu bar; it scrolls when it would pass the bottom
// of the area where it shows.
function MenuDropdown({
  items,
  onSelect,
  onClose,
}: {
  items: MenuNode[];
  onSelect: (handle: number) => void;
  onClose: () => void;
}): JSX.Element {
  const box = useRef<HTMLDivElement>(null);
  const [maxHeight, setMaxHeight] = useState<number | undefined>(undefined);
  useLayoutEffect(() => {
    const element = box.current;
    if (!element) return;
    const { top } = element.getBoundingClientRect();
    setMaxHeight(menuHeightLimit(top, wholeHeight(element), menuArea(element).bottom));
  }, [items]);
  return (
    <div
      ref={box}
      className="figure-menu-root"
      style={{
        position: 'absolute',
        top: '100%',
        left: 0,
        zIndex: 10,
        ...scrollStyle(maxHeight),
      }}
      onClick={onClose}
    >
      <MenuItems
        items={items}
        scrolls={maxHeight !== undefined}
        onSelect={(h) => {
          onClose();
          onSelect(h);
        }}
      />
    </div>
  );
}
//=============================================================================
export function FigureMenuBar({
  menus,
  onSelect,
}: {
  menus: MenuNode[];
  onSelect: (handle: number) => void;
}): JSX.Element {
  const [open, setOpen] = useState<number | null>(null);
  return (
    <div
      className="figure-menubar"
      style={{
        display: 'flex',
        // a narrow figure keeps every menu in reach on a second row
        flexWrap: 'wrap',
        background: 'var(--bg-alt, #f5f5f5)',
        color: 'var(--fg, #1f1f1f)',
        borderBottom: '1px solid var(--border, #d0d0d0)',
        position: 'relative',
        zIndex: 5,
        userSelect: 'none',
      }}
      onMouseLeave={() => setOpen(null)}
    >
      {menus.map((m, i) => {
        const hasChildren = !!m.children && m.children.length > 0;
        return (
          <div key={m.handle ?? i} style={{ position: 'relative' }}>
            <div
              style={{
                padding: '4px 12px',
                cursor: 'pointer',
                background: open === i ? 'var(--bg-tab, #e0e0e0)' : undefined,
              }}
              onClick={() => {
                if (hasChildren) setOpen(open === i ? null : i);
                else {
                  setOpen(null);
                  onSelect(m.handle);
                }
              }}
              onMouseEnter={() => {
                if (open !== null && hasChildren) setOpen(i);
              }}
            >
              {menuDisplayText(m.text)}
            </div>
            {open === i && hasChildren ? (
              <MenuDropdown items={m.children!} onSelect={onSelect} onClose={() => setOpen(null)} />
            ) : null}
          </div>
        );
      })}
    </div>
  );
}
//=============================================================================
// A part of the window, in the coordinates of the window.
export interface Area {
  left: number;
  top: number;
  right: number;
  bottom: number;
}
//=============================================================================
// Where a menu opened at a point goes; maxHeight is set for a menu that scrolls.
export interface MenuPlace {
  left: number;
  top: number;
  maxHeight?: number;
}
// Where a menu of this size opened at (x, y) goes to stay inside the window; taller
// than the window, it takes the height of the window and scrolls.
export function contextMenuPlace(
  x: number,
  y: number,
  width: number,
  height: number,
  windowWidth: number,
  windowHeight: number
): MenuPlace {
  const left = x + width > windowWidth ? Math.max(0, x - width) : x;
  const top = y + height > windowHeight ? Math.max(0, y - height) : y;
  return { left, top, maxHeight: height > windowHeight ? windowHeight : undefined };
}
//=============================================================================
// The height a menu at this top is limited to when it would pass this bottom.
export function menuHeightLimit(top: number, height: number, bottom: number): number | undefined {
  return top + height > bottom ? Math.max(0, bottom - top) : undefined;
}
//=============================================================================
// Where a submenu of this size goes beside its item to stay inside an area: its
// top from the top of the item, and whether it opens to the left of the item.
export interface SubmenuPlace {
  top: number;
  toLeft: boolean;
  // the height of the area, for a taller submenu: it scrolls
  maxHeight?: number;
}
// The edges of a menu item, in the coordinates of the window.
export interface ItemEdges {
  left: number;
  right: number;
  top: number;
}
// beside the item, its first entry level with it
const SUBMENU_BESIDE: SubmenuPlace = { top: -4, toLeft: false };
// fromLeft: its own menu opened to the left, a side it keeps while there is room
export function submenuPlace(
  item: ItemEdges,
  width: number,
  height: number,
  area: Area,
  fromLeft = false
): SubmenuPlace {
  const roomRight = item.right + width <= area.right;
  const toLeft = item.left - width >= area.left && (fromLeft || !roomRight);
  const room = area.bottom - area.top;
  const maxHeight = height > room ? room : undefined;
  const below = item.top + SUBMENU_BESIDE.top + Math.min(height, room) - area.bottom;
  // up by what would pass the bottom of the area, and never above its top
  const top = Math.max(area.top - item.top, SUBMENU_BESIDE.top - Math.max(0, below));
  return { top, toLeft, maxHeight };
}
//=============================================================================
// The top left corner, in the window, of a submenu of this width placed this way.
export function submenuCorner(item: ItemEdges, width: number, place: SubmenuPlace): Corner {
  return { left: place.toLeft ? item.left - width : item.right, top: item.top + place.top };
}
//=============================================================================
// The box of a submenu beside its item.
function submenuStyle(place: SubmenuPlace): CSSProperties {
  const side = place.toLeft ? { right: '100%' } : { left: '100%' };
  return { position: 'absolute', top: place.top, ...side, ...scrollStyle(place.maxHeight) };
}
//=============================================================================
interface Corner {
  left: number;
  top: number;
}
// The box of a submenu of a menu that scrolls: fixed, and hidden until its corner is known.
function fixedSubmenuStyle(place: SubmenuPlace, corner: Corner | null): CSSProperties {
  const at = corner ?? { left: 0, top: 0, visibility: 'hidden' as const };
  return { position: 'fixed', ...at, ...scrollStyle(place.maxHeight) };
}
//=============================================================================
// A menu limited to this height scrolls.
function scrollStyle(maxHeight: number | undefined): CSSProperties {
  return maxHeight === undefined ? {} : { maxHeight, overflowY: 'auto' };
}
//=============================================================================
// The width of the scroll bar of the menu that holds this entry, at the right of the entry.
function scrollBarWidth(row: HTMLElement): number {
  const box = row.closest<HTMLElement>('.figure-submenu, .figure-menu-root');
  return box ? box.offsetWidth - box.clientWidth : 0;
}
//=============================================================================
// The whole height of a menu: one that already scrolls is drawn shorter.
function wholeHeight(box: HTMLElement): number {
  return Math.max(box.getBoundingClientRect().height, box.scrollHeight);
}
//=============================================================================
const CLIPS = /hidden|auto|scroll|clip/;
// The part of the window where the menus under one root show: a panel around the
// root that clips its content, as a dock group does, cuts them.
function menuArea(from: Element): Area {
  const area = { left: 0, top: 0, right: window.innerWidth, bottom: window.innerHeight };
  const root = from.closest('.figure-menu-root');
  for (let box = root?.parentElement; box; box = box.parentElement) {
    const { overflowX, overflowY } = getComputedStyle(box);
    if (!CLIPS.test(overflowX) && !CLIPS.test(overflowY)) continue;
    const cut = box.getBoundingClientRect();
    area.left = Math.max(area.left, cut.left);
    area.top = Math.max(area.top, cut.top);
    area.right = Math.min(area.right, cut.right);
    area.bottom = Math.min(area.bottom, cut.bottom);
  }
  return area;
}
//=============================================================================
