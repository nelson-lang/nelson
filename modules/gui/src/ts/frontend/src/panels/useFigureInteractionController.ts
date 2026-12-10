//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useEffect, useRef } from 'react';
import {
  createInteractionController,
  type InteractionController,
} from './figureInteractionController';
//=============================================================================
type Options = {
  handle: number;
  mode: boolean;
  textEdit: boolean;
  blockingInput: boolean;
};
//=============================================================================
// The interaction controller of a figure panel, fed by the window: the release
// ends the gesture, the motion turns a press into a drag, and Escape, the loss
// of focus or a cancelled pointer end it without applying it.
export function useFigureInteractionController(options: Options): InteractionController {
  const controller = useRef<{ handle: number; value: InteractionController } | null>(null);
  if (!controller.current || controller.current.handle !== options.handle) {
    controller.current?.value.cancel('lostcapture');
    controller.current = { handle: options.handle, value: createInteractionController() };
  }
  const current = controller.current.value;
  useEffect(() => {
    current.setMode(options.mode);
    current.setTextEdit(options.textEdit);
    current.setBlockingInput(options.blockingInput);
  }, [current, options.mode, options.textEdit, options.blockingInput]);
  useEffect(() => {
    const move = (event: MouseEvent) => current.move(event.clientX, event.clientY);
    const up = () => current.release();
    const blur = () => current.cancel('blur');
    const pointerCancel = () => current.cancel('pointercancel');
    const key = (event: KeyboardEvent) => {
      if (event.key !== 'Escape' || !current.cancel('escape')) return;
      event.preventDefault();
      event.stopPropagation();
    };
    window.addEventListener('mousemove', move);
    window.addEventListener('mouseup', up);
    window.addEventListener('blur', blur);
    window.addEventListener('pointercancel', pointerCancel);
    window.addEventListener('keydown', key, true);
    return () => {
      window.removeEventListener('mousemove', move);
      window.removeEventListener('mouseup', up);
      window.removeEventListener('blur', blur);
      window.removeEventListener('pointercancel', pointerCancel);
      window.removeEventListener('keydown', key, true);
      current.cancel('lostcapture');
    };
  }, [current]);
  return current;
}
//=============================================================================
