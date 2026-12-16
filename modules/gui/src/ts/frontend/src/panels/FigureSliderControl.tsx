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
  useEffect,
  useRef,
  useState,
  type CSSProperties,
  type InputHTMLAttributes,
  type RefObject,
} from 'react';
import type { UIControl } from '../rpc/types';
import { controlToSvg } from './figureSvg';
import { flushValueChanging, valueChanging } from './uiValueChanging';
//=============================================================================
type ActionHandler = (control: UIControl, value: number, text: string) => void;
//=============================================================================
// The native change event of a range input comes when the user lets the thumb go (or
// presses a key): the value is settled then; the input events before are the live value.
function useSettledValue(
  ref: RefObject<HTMLInputElement | null>,
  settle: (value: number) => void
): void {
  const latest = useRef(settle);
  latest.current = settle;
  useEffect(() => {
    const input = ref.current;
    if (!input) return undefined;
    const onChange = () => latest.current(Number(input.value));
    input.addEventListener('change', onChange);
    return () => input.removeEventListener('change', onChange);
  }, [ref]);
}
//=============================================================================
// A slider drawn by the browser: Callback (ValueChangedFcn) when the thumb is let go.
export function FigureRangeInput({
  control: c,
  onAction,
  ...rest
}: {
  control: UIControl;
  onAction: ActionHandler;
} & InputHTMLAttributes<HTMLInputElement>): JSX.Element {
  const ref = useRef<HTMLInputElement>(null);
  useSettledValue(ref, (next) => {
    flushValueChanging(c.handle);
    onAction(c, next, c.text);
  });
  return (
    <input
      {...rest}
      ref={ref}
      type="range"
      onChange={(event) => valueChanging(c, Number(event.target.value), onAction)}
    />
  );
}
//=============================================================================
export function FigureSliderControl({
  control: c,
  box,
  onAction,
}: {
  control: UIControl;
  box: CSSProperties;
  onAction: ActionHandler;
}): JSX.Element {
  const vertical = c.data?.vertical ?? false;
  const [value, setValue] = useState(c.value);
  useEffect(() => setValue(c.value), [c.value]);
  const ref = useRef<HTMLInputElement>(null);
  useSettledValue(ref, (next) => {
    flushValueChanging(c.handle);
    onAction(c, next, c.text);
  });
  return (
    <div className="figure-uicontrol" style={{ ...box, background: undefined }}>
      <svg
        width={c.w}
        height={c.h}
        viewBox={`0 0 ${c.w} ${c.h}`}
        style={{ position: 'absolute', overflow: 'visible', pointerEvents: 'none' }}
        // the thumb follows the pointer before the engine takes the value
        dangerouslySetInnerHTML={{ __html: controlToSvg({ ...c, value, x: 0, y: 0 }) }}
      />
      <input
        ref={ref}
        type="range"
        title={c.tooltip || undefined}
        aria-label={c.tooltip || 'Slider'}
        aria-orientation={vertical ? 'vertical' : 'horizontal'}
        disabled={!c.enabled}
        min={c.min}
        max={c.max}
        step="any"
        value={value}
        style={{
          position: 'absolute',
          margin: 0,
          opacity: 0,
          left: 0,
          top: vertical ? 0 : -20,
          width: vertical ? 32 : c.w,
          height: vertical ? c.h : 24,
          writingMode: vertical ? 'vertical-lr' : undefined,
          direction: vertical ? 'rtl' : undefined,
          cursor: c.enabled ? 'pointer' : 'default',
        }}
        onChange={(event) => {
          const next = Number(event.target.value);
          setValue(next);
          valueChanging(c, next, onAction);
        }}
      />
    </div>
  );
}
//=============================================================================
