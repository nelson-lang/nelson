//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { NativeMenuItem } from '@nelson/native-menu';
import { DesktopIcon } from './DesktopIcon';
import { shortcutText } from '../desktop/nativeMenu';
//=============================================================================
export type PageMenuRow =
  | { kind: 'rule' }
  | { kind: 'section'; label: string }
  | { kind: 'item'; item: NativeMenuItem };
//=============================================================================
// A menu the page draws is one list: a submenu is a section under its label, between two
// rules, and a section with nothing to run is left out.
export function pageMenuRows(items: NativeMenuItem[]): PageMenuRow[] {
  const rows: PageMenuRow[] = [];
  for (const row of rowsOf(items)) {
    // no rule at the start of the list, nor after another one
    if (row.kind === 'rule' && rows[rows.length - 1]?.kind !== 'item') continue;
    rows.push(row);
  }
  // nor at its end
  if (rows[rows.length - 1]?.kind === 'rule') rows.pop();
  return rows;
}
//=============================================================================
interface MenuContentsProps {
  items: NativeMenuItem[];
  // runs an action of the desktop by its id, then closes the menu
  run: (action: string) => void;
}
//=============================================================================
// The items of a menu of the descriptor of the desktop, drawn by the page.
export function MenuContents({ items, run }: MenuContentsProps): JSX.Element {
  return (
    <>
      {pageMenuRows(items).map((row, index) =>
        row.kind === 'rule' ? (
          <hr key={index} />
        ) : row.kind === 'section' ? (
          <div key={index} className="menu__section">
            {row.label}
          </div>
        ) : (
          <MenuButton key={row.item.action} item={row.item} run={run} />
        )
      )}
    </>
  );
}
//=============================================================================
interface MenuButtonProps {
  item: NativeMenuItem;
  run: (action: string) => void;
}
//=============================================================================
function MenuButton({ item, run }: MenuButtonProps): JSX.Element {
  const checkable = !!item.radio || item.checked !== undefined;
  return (
    <button
      role={item.radio ? 'menuitemradio' : checkable ? 'menuitemcheckbox' : 'menuitem'}
      aria-checked={checkable ? !!item.checked : undefined}
      disabled={item.enabled === false}
      title={item.tooltip}
      onClick={() => run(item.action ?? '')}
    >
      {checkable ? (
        <span className="menu__check">
          {item.checked ? <DesktopIcon name="check" size={16} /> : null}
        </span>
      ) : null}
      <span className="menu__label">{item.label}</span>
      {item.shortcut ? <kbd>{shortcutText(item.shortcut)}</kbd> : null}
    </button>
  );
}
//=============================================================================
function rowsOf(items: NativeMenuItem[]): PageMenuRow[] {
  const rows: PageMenuRow[] = [];
  for (const item of items) {
    if (item.separator) {
      rows.push({ kind: 'rule' });
    } else if (item.items) {
      const inner = rowsOf(item.items);
      const runs = inner.some((row) => row.kind === 'item' && row.item.enabled !== false);
      if (!runs) continue;
      rows.push({ kind: 'rule' }, { kind: 'section', label: item.label ?? '' }, ...inner, {
        kind: 'rule',
      });
    } else if (item.action) {
      // an item the system runs by itself (hide, minimize) has no place in the page
      rows.push({ kind: 'item', item });
    }
  }
  return rows;
}
//=============================================================================
