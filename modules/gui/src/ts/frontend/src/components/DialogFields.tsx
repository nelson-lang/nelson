//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { t } from '../i18n';
//=============================================================================
// The fields of the color and font dialogs, shared by the engine dialogs and the
// context menu of the plot edit mode.
//=============================================================================
export const FONT_FAMILIES = [
  'Arial',
  'Helvetica',
  'Times New Roman',
  'Courier New',
  'Consolas',
  'Georgia',
  'Verdana',
];
//=============================================================================
export interface DialogFont {
  family: string;
  size: number;
  bold: boolean;
  italic: boolean;
}
//=============================================================================
export function ColorFields({
  color,
  onChange,
}: {
  color: string;
  onChange: (color: string) => void;
}): JSX.Element {
  return (
    <div className="dialog-card__body">
      <label className="dialog-field dialog-field--color">
        <input type="color" value={color} onChange={(e) => onChange(e.target.value)} />
        <span className="browser__mono">{color}</span>
      </label>
    </div>
  );
}
//=============================================================================
export function FontFields({
  font,
  onChange,
}: {
  font: DialogFont;
  onChange: (font: DialogFont) => void;
}): JSX.Element {
  return (
    <div className="dialog-card__body">
      <label className="dialog-field">
        <span className="dialog-field__label">{t('&Font')}</span>
        <select value={font.family} onChange={(e) => onChange({ ...font, family: e.target.value })}>
          {(FONT_FAMILIES.includes(font.family)
            ? FONT_FAMILIES
            : [font.family, ...FONT_FAMILIES]
          ).map((fam) => (
            <option key={fam} value={fam}>
              {fam}
            </option>
          ))}
        </select>
      </label>
      <label className="dialog-field">
        <span className="dialog-field__label">{t('Size')}</span>
        <input
          type="number"
          min={4}
          max={200}
          value={font.size}
          onChange={(e) => onChange({ ...font, size: Number(e.target.value) || 10 })}
        />
      </label>
      <label className="dialog-field dialog-field--check">
        <input
          type="checkbox"
          checked={font.bold}
          onChange={(e) => onChange({ ...font, bold: e.target.checked })}
        />
        <span>{t('Bold')}</span>
      </label>
      <label className="dialog-field dialog-field--check">
        <input
          type="checkbox"
          checked={font.italic}
          onChange={(e) => onChange({ ...font, italic: e.target.checked })}
        />
        <span>{t('Italic')}</span>
      </label>
      <div
        className="dialog-font__preview"
        style={{
          fontFamily: font.family,
          fontSize: Math.min(font.size, 32),
          fontWeight: font.bold ? 700 : 400,
          fontStyle: font.italic ? 'italic' : 'normal',
        }}
      >
        AaBbYyZz 123
      </div>
    </div>
  );
}
//=============================================================================
