//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useLayoutEffect, useRef, useState } from 'react';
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
}: {
  items: MenuNode[];
  onSelect: (handle: number) => void;
}): JSX.Element {
  return (
    <ul
      style={{
        listStyle: 'none',
        margin: 0,
        padding: '4px 0',
        minWidth: 160,
        background: '#fff',
        border: '1px solid #b0b0b0',
        boxShadow: '0 2px 8px rgba(0,0,0,0.25)',
      }}
    >
      {items.map((it, i) => {
        const hasChildren = !!it.children && it.children.length > 0;
        return (
          <li
            key={it.handle ?? i}
            className="figure-menu-item"
            style={{
              position: 'relative',
              borderTop: it.separator ? '1px solid #e0e0e0' : undefined,
            }}
          >
            <div
              style={{
                position: 'relative',
                padding: '3px 22px 3px 24px',
                whiteSpace: 'nowrap',
                color: it.disabled ? '#999' : undefined,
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
                <span
                  className="figure-menu-accelerator"
                  style={{ marginLeft: 24, float: 'right' }}
                >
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
                className="figure-submenu"
                style={{ position: 'absolute', top: -4, left: '100%' }}
              >
                <MenuItems items={it.children!} onSelect={onSelect} />
              </div>
            ) : null}
          </li>
        );
      })}
    </ul>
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
  // upwards, so that it stays inside the window
  const box = useRef<HTMLDivElement>(null);
  const [place, setPlace] = useState({ left: x, top: y });
  useLayoutEffect(() => {
    const element = box.current;
    if (!element) return;
    const { width, height } = element.getBoundingClientRect();
    setPlace(contextMenuPlace(x, y, width, height, window.innerWidth, window.innerHeight));
  }, [x, y, items]);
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
        style={{ position: 'fixed', top: place.top, left: place.left }}
        onClick={(e) => e.stopPropagation()}
      >
        <MenuItems
          items={items}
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
        background: '#f5f5f5',
        borderBottom: '1px solid #d0d0d0',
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
                background: open === i ? '#e0e0e0' : undefined,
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
              <div
                style={{ position: 'absolute', top: '100%', left: 0, zIndex: 10 }}
                onClick={() => setOpen(null)}
              >
                <MenuItems
                  items={m.children!}
                  onSelect={(h) => {
                    setOpen(null);
                    onSelect(h);
                  }}
                />
              </div>
            ) : null}
          </div>
        );
      })}
    </div>
  );
}
//=============================================================================
// Where a menu of this size opened at (x, y) goes to stay inside the window.
export function contextMenuPlace(
  x: number,
  y: number,
  width: number,
  height: number,
  windowWidth: number,
  windowHeight: number
): { left: number; top: number } {
  const left = x + width > windowWidth ? Math.max(0, x - width) : x;
  const top = y + height > windowHeight ? Math.max(0, y - height) : y;
  return { left, top };
}
//=============================================================================
