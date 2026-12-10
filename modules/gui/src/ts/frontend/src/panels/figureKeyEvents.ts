//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
export type FigureKeyEventPayload = {
  handle: number;
  pressed: boolean;
  character: string;
  key: string;
  shift: boolean;
  control: boolean;
  alt: boolean;
  meta: boolean;
};
//=============================================================================
// Key names follow the reference: lower-case names of the key itself, whatever
// the modifiers ('a' for shift+a, '1' for shift+1, 'leftarrow', 'return'...).
const namedKeys: Record<string, string> = {
  ArrowDown: 'downarrow',
  ArrowLeft: 'leftarrow',
  ArrowRight: 'rightarrow',
  ArrowUp: 'uparrow',
  Escape: 'escape',
  Enter: 'return',
  ' ': 'space',
  Backspace: 'backspace',
  Delete: 'delete',
  Tab: 'tab',
  Shift: 'shift',
  Control: 'control',
  Alt: 'alt',
  AltGraph: 'alt',
  Home: 'home',
  End: 'end',
  PageUp: 'pageup',
  PageDown: 'pagedown',
  Insert: 'insert',
  CapsLock: 'capslock',
  NumLock: 'numlock',
  ScrollLock: 'scrolllock',
  Pause: 'pause',
  PrintScreen: 'printscreen',
  ContextMenu: 'contextmenu',
};
//=============================================================================
// Keys named by their position: digits and punctuation keep their name when
// shift changes the character they type.
const codeKeys: Record<string, string> = {
  Minus: 'hyphen',
  Equal: 'equal',
  BracketLeft: 'leftbracket',
  BracketRight: 'rightbracket',
  Backslash: 'backslash',
  Semicolon: 'semicolon',
  Quote: 'quote',
  Comma: 'comma',
  Period: 'period',
  Slash: 'slash',
  Backquote: 'backquote',
  NumpadAdd: 'add',
  NumpadSubtract: 'subtract',
  NumpadMultiply: 'multiply',
  NumpadDivide: 'divide',
  NumpadDecimal: 'decimal',
  NumpadEnter: 'return',
};
//=============================================================================
export type FigureKeyEventSource = Pick<
  KeyboardEvent,
  'key' | 'shiftKey' | 'ctrlKey' | 'altKey' | 'metaKey'
> &
  Partial<Pick<KeyboardEvent, 'code'>>;
//=============================================================================
export function referenceKeyName(
  event: Pick<KeyboardEvent, 'key'> & Partial<Pick<KeyboardEvent, 'code'>>,
  isMac = false
): string {
  const code = event.code ?? '';
  if (event.key === 'Meta' || event.key === 'OS') return isMac ? 'command' : 'windows';
  const named = namedKeys[event.key];
  if (named) return named;
  if (/^F\d{1,2}$/.test(event.key)) return event.key.toLowerCase();
  if (codeKeys[code]) return codeKeys[code];
  const digit = /^(?:Digit|Numpad)(\d)$/.exec(code);
  if (digit) return code.startsWith('Numpad') ? `numpad${digit[1]}` : digit[1];
  return event.key.toLowerCase();
}
//=============================================================================
function isMacPlatform(): boolean {
  return typeof navigator !== 'undefined' && /Mac/i.test(navigator.platform ?? '');
}
//=============================================================================
export function figureKeyEventPayload(
  handle: number,
  event: FigureKeyEventSource,
  pressed: boolean
): FigureKeyEventPayload {
  const character = event.key.length === 1 ? event.key : '';
  return {
    handle,
    pressed,
    character,
    key: referenceKeyName(event, isMacPlatform()),
    shift: event.shiftKey,
    control: event.ctrlKey,
    alt: event.altKey,
    meta: event.metaKey,
  };
}
//=============================================================================
// Handle of the uicontrol that holds the focus at `target`, if any: its
// KeyPressFcn takes the keys instead of the figure one.
export function focusedControlHandle(target: EventTarget | null): number | undefined {
  if (!(target instanceof Element)) return undefined;
  const value = target.closest('[data-control-handle]')?.getAttribute('data-control-handle');
  const handle = value ? Number(value) : NaN;
  return Number.isFinite(handle) ? handle : undefined;
}
//=============================================================================
