//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { act, createElement, type ReactElement } from 'react';
import { createRoot } from 'react-dom/client';
import { afterEach, describe, expect, it, vi } from 'vitest';
import {
  ContextMenuPopup,
  FigureMenuBar,
  contextMenuPlace,
  menuHeightLimit,
  submenuCorner,
  submenuPlace,
} from '../../src/panels/FigureMenuBar';
import type { MenuNode } from '../../src/rpc/types';
//=============================================================================
describe('contextMenuPlace', () => {
  it('opens at the pointer when the menu fits', () => {
    expect(contextMenuPlace(100, 100, 150, 120, 1280, 720)).toEqual({ left: 100, top: 100 });
  });
  it('opens upwards near the bottom and to the left near the right', () => {
    expect(contextMenuPlace(100, 650, 150, 120, 1280, 720)).toEqual({ left: 100, top: 530 });
    expect(contextMenuPlace(1200, 100, 150, 120, 1280, 720)).toEqual({ left: 1050, top: 100 });
  });
  it('never leaves the window by the top or the left', () => {
    expect(contextMenuPlace(50, 60, 150, 100, 120, 100)).toEqual({ left: 0, top: 0 });
  });
  it('takes the height of the window and scrolls when it is taller than the window', () => {
    expect(contextMenuPlace(100, 300, 150, 900, 1280, 720)).toEqual({
      left: 100,
      top: 0,
      maxHeight: 720,
    });
    expect(contextMenuPlace(100, 300, 150, 720, 1280, 720).maxHeight).toBeUndefined();
  });
});
//=============================================================================
describe('menuHeightLimit', () => {
  it('has no limit for a menu that ends above the bottom', () => {
    expect(menuHeightLimit(130, 200, 400)).toBeUndefined();
    expect(menuHeightLimit(130, 270, 400)).toBeUndefined();
  });
  it('is the room down to the bottom for a menu that would pass it', () => {
    expect(menuHeightLimit(130, 500, 400)).toBe(270);
    expect(menuHeightLimit(450, 500, 400)).toBe(0);
  });
});
//=============================================================================
describe('submenuPlace', () => {
  const item = { left: 100, right: 260, top: 300 };
  const area = { left: 0, top: 0, right: 1280, bottom: 720 };
  it('opens beside the item when the submenu fits', () => {
    expect(submenuPlace(item, 160, 120, area)).toEqual({ top: -4, toLeft: false });
  });
  it('moves up by what would leave the area by the bottom', () => {
    expect(submenuPlace({ ...item, top: 650 }, 160, 120, area)).toEqual({
      top: -50,
      toLeft: false,
    });
  });
  it('fills the area when it is as high as the area', () => {
    expect(submenuPlace(item, 160, 720, area)).toEqual({ top: -300, toLeft: false });
  });
  it('starts at the top of the area and scrolls when it is taller than the area', () => {
    expect(submenuPlace({ ...item, top: 200 }, 160, 900, area)).toEqual({
      top: -200,
      toLeft: false,
      maxHeight: 720,
    });
  });
  it('has no height limit when it fits in the area', () => {
    expect(submenuPlace(item, 160, 120, area).maxHeight).toBeUndefined();
    expect(submenuPlace({ ...item, top: 650 }, 160, 120, area).maxHeight).toBeUndefined();
  });
  it('never starts above the top of the area', () => {
    expect(submenuPlace({ ...item, top: 2 }, 160, 120, area).top).toBe(-2);
    expect(submenuPlace({ ...item, top: 2 }, 160, 900, area).top).toBe(-2);
  });
  it('opens to the left near the right of the area, when there is room', () => {
    expect(submenuPlace({ ...item, left: 1100, right: 1260 }, 160, 120, area).toLeft).toBe(true);
    expect(submenuPlace(item, 160, 120, { ...area, right: 300 }).toLeft).toBe(false);
  });
  it('keeps the left side of its own menu while there is room on the left', () => {
    const inner = { left: 500, right: 660, top: 300 };
    expect(submenuPlace(inner, 160, 120, area).toLeft).toBe(false);
    expect(submenuPlace(inner, 160, 120, area, true).toLeft).toBe(true);
    expect(submenuPlace(item, 160, 120, area, true).toLeft).toBe(false);
  });
  it('stays inside an area smaller than the window, as the one of a dock group', () => {
    const group = { left: 313, top: 71, right: 1100, bottom: 395 };
    // up to the bottom of the group, and its height when taller
    expect(submenuPlace({ left: 400, right: 560, top: 380 }, 160, 120, group).top).toBe(-105);
    expect(submenuPlace({ left: 400, right: 560, top: 200 }, 160, 400, group)).toEqual({
      top: -129,
      toLeft: false,
      maxHeight: 324,
    });
    // to the left only with room on the left of the item inside the group
    expect(submenuPlace({ left: 930, right: 1090, top: 200 }, 160, 120, group).toLeft).toBe(true);
    expect(submenuPlace({ left: 400, right: 560, top: 200 }, 160, 120, group, true).toLeft).toBe(
      false
    );
  });
});
//=============================================================================
describe('submenuCorner', () => {
  const item = { left: 500, right: 660, top: 300 };
  it('is at the right of the item, at the top the place gives', () => {
    expect(submenuCorner(item, 160, { top: -50, toLeft: false })).toEqual({ left: 660, top: 250 });
  });
  it('is one width to the left of the item for a submenu that opens to the left', () => {
    expect(submenuCorner(item, 160, { top: -4, toLeft: true })).toEqual({ left: 340, top: 296 });
  });
});
//=============================================================================
// The menus drawn in the page, with the boxes a browser would lay out.
afterEach(() => {
  vi.restoreAllMocks();
  document.body.innerHTML = '';
});
const rect = (left: number, top: number, width: number, height: number): DOMRect =>
  ({ left, top, width, height, right: left + width, bottom: top + height }) as DOMRect;
const menu: MenuNode[] = [
  {
    handle: 1,
    text: 'Location',
    children: [{ handle: 2, text: 'Southwest', children: [{ handle: 4, text: 'Outside' }] }],
  },
  { handle: 3, text: 'Delete' },
];
interface Layout {
  // the place of the entries, 160 wide, and the height of a submenu, 160 wide
  itemTop: number;
  itemLeft?: number;
  height?: number;
  // the top and the height of the first menu
  rootTop?: number;
  rootHeight?: number;
  // where a fixed box with left and top at zero is drawn
  origin?: { left: number; top: number };
  // the box of a dock group around the menu bar, which clips
  dock?: DOMRect;
  // what a menu that scrolls is wider by
  scrollBar?: number;
}
function layout(sizes: Layout): void {
  const { itemTop, itemLeft = 100, height = 120, rootTop = 0, rootHeight = 60 } = sizes;
  const origin = sizes.origin ?? { left: 0, top: 0 };
  const width = (box: HTMLElement): number =>
    160 + (box.style.overflowY === 'auto' ? (sizes.scrollBar ?? 0) : 0);
  // the entries of a submenu are on the side of their opening entry where it opened
  const leftOf = (entry: HTMLElement): number => {
    const box = entry.parentElement?.closest<HTMLElement>('.figure-submenu');
    if (!box) return itemLeft;
    return leftOf(box.parentElement as HTMLElement) + (box.style.right === '100%' ? -160 : 160);
  };
  // a menu that scrolls is measured at its height limit
  const drawn = (box: HTMLElement, whole: number): number => {
    const limit = parseFloat(box.style.maxHeight);
    return Number.isNaN(limit) ? whole : Math.min(whole, limit);
  };
  vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', true);
  vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (
    this: HTMLElement
  ) {
    if (this.classList.contains('figure-submenu')) {
      if (this.style.position !== 'fixed') {
        return rect(itemLeft + 160, itemTop - 4, width(this), drawn(this, height));
      }
      const left = origin.left + parseFloat(this.style.left);
      const top = origin.top + parseFloat(this.style.top);
      return rect(left, top, width(this), drawn(this, height));
    }
    if (this.classList.contains('figure-menu-item')) return rect(leftOf(this), itemTop, 160, 24);
    if (this.classList.contains('figure-menu-root')) {
      return rect(itemLeft, rootTop, width(this), drawn(this, rootHeight));
    }
    return this.classList.contains('dock') && sizes.dock ? sizes.dock : rect(0, 0, 0, 0);
  });
  vi.spyOn(Element.prototype, 'scrollHeight', 'get').mockImplementation(function (this: Element) {
    if (this.classList.contains('figure-submenu')) return height;
    return this.classList.contains('figure-menu-root') ? rootHeight : 0;
  });
  // the scroll bar is in the width of a menu and out of the width of its content
  vi.spyOn(HTMLElement.prototype, 'offsetWidth', 'get').mockImplementation(function (
    this: HTMLElement
  ) {
    return width(this);
  });
  vi.spyOn(Element.prototype, 'clientWidth', 'get').mockReturnValue(160);
}
function mount(menus: ReactElement): void {
  const host = document.createElement('div');
  document.body.appendChild(host);
  const root = createRoot(host);
  act(() => root.render(menus));
}
// Moves the pointer onto the first entry of a menu and gives the submenu of that entry.
function hoverFirstEntry(menuBox: ParentNode = document): HTMLElement {
  const entry = menuBox.querySelector('.figure-menu-item') as HTMLElement;
  act(() => {
    entry.dispatchEvent(new MouseEvent('mouseover', { bubbles: true, relatedTarget: null }));
  });
  return entry.querySelector('.figure-submenu') as HTMLElement;
}
// Opens a context menu at the place of its entries and gives its box.
function openContextMenu(sizes: Layout): HTMLElement {
  layout(sizes);
  mount(
    createElement(ContextMenuPopup, {
      items: menu,
      x: sizes.itemLeft ?? 100,
      y: sizes.itemTop,
      onSelect: () => undefined,
      onClose: () => undefined,
    })
  );
  return document.querySelector('.figure-menu-root') as HTMLElement;
}
// Opens the only menu of a menu bar, inside a dock group when one is given, and gives its box.
function openMenuBar(sizes: Layout): HTMLElement {
  layout(sizes);
  const bar = createElement(FigureMenuBar, {
    menus: [{ handle: 9, text: 'Tools', children: menu }],
    onSelect: () => undefined,
  });
  const clips = { overflowX: 'hidden', overflowY: 'hidden' } as const;
  mount(sizes.dock ? createElement('div', { className: 'dock', style: clips }, bar) : bar);
  act(() => (document.querySelector('.figure-menubar > div > div') as HTMLElement).click());
  return document.querySelector('.figure-menu-root') as HTMLElement;
}
//=============================================================================
describe('a submenu of a figure menu', () => {
  // The submenu of Location in a context menu, once its entry is hovered.
  function hoverLocation(itemTop: number, itemLeft = 100, height = 120): HTMLElement {
    openContextMenu({ itemTop, itemLeft, height });
    return hoverFirstEntry();
  }
  it('opens beside its entry when it fits in the window', () => {
    const submenu = hoverLocation(200);
    expect(submenu.style.position).toBe('absolute');
    expect(submenu.style.top).toBe('-4px');
    expect(submenu.style.left).toBe('100%');
    expect(submenu.style.right).toBe('');
    expect(submenu.style.maxHeight).toBe('');
    expect(submenu.style.overflowY).toBe('');
  });
  it('moves up to stay inside the window when its entry is near the bottom', () => {
    const itemTop = window.innerHeight - 30;
    const submenu = hoverLocation(itemTop);
    // its bottom is the bottom of the window
    expect(itemTop + parseFloat(submenu.style.top) + 120).toBe(window.innerHeight);
    expect(submenu.textContent).toContain('Southwest');
  });
  it('opens to the left of its entry near the right of the window', () => {
    const submenu = hoverLocation(200, window.innerWidth - 170);
    expect(submenu.style.right).toBe('100%');
    expect(submenu.style.left).toBe('');
    expect(submenu.style.top).toBe('-4px');
  });
  it('keeps opening to the left under a submenu opened to the left', () => {
    const second = hoverLocation(200, window.innerWidth - 170);
    // the entry of the second level has room on both sides
    const third = hoverFirstEntry(second);
    expect(third.style.right).toBe('100%');
    expect(third.style.left).toBe('');
    expect(third.textContent).toBe('Outside');
  });
  it('opens to the right under a submenu opened to the right', () => {
    const third = hoverFirstEntry(hoverLocation(200, 300));
    expect(third.style.left).toBe('100%');
    expect(third.style.right).toBe('');
  });
  it('takes the height of the window and scrolls when it is taller than the window', () => {
    const submenu = hoverLocation(200, 100, window.innerHeight + 300);
    expect(200 + parseFloat(submenu.style.top)).toBe(0);
    expect(submenu.style.maxHeight).toBe(`${window.innerHeight}px`);
    expect(submenu.style.overflowY).toBe('auto');
    // hovered again, it is measured at its limit and still scrolls
    expect(hoverFirstEntry().style.maxHeight).toBe(`${window.innerHeight}px`);
  });
  it('is a fixed box beside its entry under a submenu that scrolls', () => {
    const origin = { left: 40, top: 71 };
    openContextMenu({ itemTop: 200, height: window.innerHeight + 300, origin });
    const second = hoverFirstEntry();
    const third = hoverFirstEntry(second);
    expect(third.style.position).toBe('fixed');
    // at the right of the entry of the second level and at the top of the window
    expect(origin.left + parseFloat(third.style.left)).toBe(100 + 160 + 160);
    expect(origin.top + parseFloat(third.style.top)).toBe(0);
    // hovered again, it stays there
    const { left, top } = third.style;
    hoverFirstEntry(second);
    expect([third.style.left, third.style.top]).toEqual([left, top]);
  });
  it('is not shown under a menu that scrolls before its corner is known', () => {
    openContextMenu({ itemTop: 300, rootHeight: window.innerHeight + 200 });
    const submenu = document.querySelector('.figure-submenu') as HTMLElement;
    expect(submenu.style.visibility).toBe('hidden');
    expect(hoverFirstEntry().style.visibility).toBe('');
  });
  it('opens beyond the scroll bar of a menu that scrolls', () => {
    openContextMenu({ itemTop: 300, rootHeight: window.innerHeight + 200, scrollBar: 15 });
    // the entry ends where the scroll bar of its menu starts
    expect(hoverFirstEntry().style.left).toBe(`${100 + 160 + 15}px`);
  });
  it('is placed with the width of its scroll bar once it scrolls', () => {
    const itemLeft = window.innerWidth - 170;
    const sizes = { itemTop: 200, itemLeft, height: window.innerHeight + 300, scrollBar: 15 };
    openContextMenu({ ...sizes, rootHeight: window.innerHeight + 200 });
    const submenu = hoverFirstEntry();
    // a fixed box to the left of its entry, which it does not cover
    expect(submenu.style.overflowY).toBe('auto');
    expect(parseFloat(submenu.style.left) + 160 + 15).toBe(itemLeft);
  });
  it('moves up in the menu bar of a figure as in a context menu', () => {
    const itemTop = window.innerHeight - 30;
    openMenuBar({ itemTop });
    const submenu = hoverFirstEntry();
    expect(itemTop + parseFloat(submenu.style.top) + 120).toBe(window.innerHeight);
  });
  it('stays inside the dock group that clips the menu bar of a docked figure', () => {
    const dock = rect(300, 70, 600, 330);
    openMenuBar({ itemTop: 380, itemLeft: 720, dock });
    const submenu = hoverFirstEntry();
    // up to the bottom of the group, and to the left of its entry
    expect(380 + parseFloat(submenu.style.top) + 120).toBe(dock.bottom);
    expect(submenu.style.right).toBe('100%');
  });
});
//=============================================================================
describe('a menu taller than its room', () => {
  it('a context menu takes the height of the window and scrolls', () => {
    const root = openContextMenu({ itemTop: 300, rootHeight: window.innerHeight + 200 });
    expect(root.style.top).toBe('0px');
    expect(root.style.maxHeight).toBe(`${window.innerHeight}px`);
    expect(root.style.overflowY).toBe('auto');
    // its submenus are fixed boxes, which it does not cut
    const submenu = hoverFirstEntry();
    expect(submenu.style.position).toBe('fixed');
    expect(submenu.style.left).toBe('260px');
    expect(submenu.style.top).toBe('296px');
  });
  it('a context menu that scrolls is placed with the width of its scroll bar', () => {
    const itemLeft = window.innerWidth - 100;
    const rootHeight = window.innerHeight + 200;
    const root = openContextMenu({ itemTop: 300, itemLeft, rootHeight, scrollBar: 15 });
    // to the left of the pointer, its scroll bar included
    expect(parseFloat(root.style.left) + 160 + 15).toBe(itemLeft);
  });
  it('a context menu that fits does not scroll and keeps its submenus beside their entries', () => {
    const root = openContextMenu({ itemTop: 300, rootTop: 300 });
    expect(root.style.maxHeight).toBe('');
    expect(root.style.overflowY).toBe('');
    expect(hoverFirstEntry().style.position).toBe('absolute');
  });
  it('the menu of a menu bar scrolls in the room down to the bottom of the window', () => {
    const root = openMenuBar({ itemTop: 150, rootTop: 130, rootHeight: window.innerHeight });
    expect(root.style.maxHeight).toBe(`${window.innerHeight - 130}px`);
    expect(root.style.overflowY).toBe('auto');
    expect(hoverFirstEntry().style.position).toBe('fixed');
  });
  it('the menu of a docked menu bar scrolls in the room down to the bottom of its group', () => {
    const dock = rect(300, 70, 600, 330);
    const root = openMenuBar({ itemTop: 150, rootTop: 130, rootHeight: 500, dock });
    expect(root.style.maxHeight).toBe('270px');
  });
  it('the menu of a menu bar that fits has no height limit', () => {
    const root = openMenuBar({ itemTop: 150, rootTop: 130, rootHeight: 200 });
    expect(root.style.maxHeight).toBe('');
    expect(hoverFirstEntry().style.position).toBe('absolute');
  });
});
//=============================================================================
