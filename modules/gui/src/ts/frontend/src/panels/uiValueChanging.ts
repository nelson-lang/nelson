//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { UIControl } from '../rpc/types';
//=============================================================================
// The live value of a control the user drags or types in goes to the engine, which runs
// ValueChangingFcn without changing Value; one per control and per frame at most.
//=============================================================================
export type LiveValue = number | number[] | string;
type Send = (control: UIControl, value: number, text: string) => void;
//=============================================================================
export function changingText(live: LiveValue): string {
  return JSON.stringify({ changing: live });
}
//=============================================================================
interface Pending {
  control: UIControl;
  live: LiveValue;
  send: Send;
}
const pending = new Map<number, Pending>();
let frame: number | null = null;
//=============================================================================
function sendPending(item: Pending): void {
  const value = typeof item.live === 'number' ? item.live : item.control.value;
  item.send(item.control, value, changingText(item.live));
}
//=============================================================================
function flushAll(): void {
  frame = null;
  const items = [...pending.values()];
  pending.clear();
  items.forEach(sendPending);
}
//=============================================================================
export function valueChanging(control: UIControl, live: LiveValue, send: Send): void {
  if (!control.changing) return;
  pending.set(control.handle, { control, live, send });
  if (frame === null) frame = requestAnimationFrame(flushAll);
}
//=============================================================================
// the last live value goes before the value the user settles on
export function flushValueChanging(handle: number): void {
  const item = pending.get(handle);
  if (!item) return;
  pending.delete(handle);
  sendPending(item);
}
//=============================================================================
