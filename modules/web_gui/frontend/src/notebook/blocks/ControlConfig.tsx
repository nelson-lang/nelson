//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { t } from '../../i18n';
//=============================================================================
interface ControlConfigProps {
  block: { props: Record<string, unknown> };
  editor: { updateBlock: (block: unknown, update: unknown) => void };
  /** show the slider-only "Run on" option */
  slider?: boolean;
  /** show the drop-down-only "Items from variable" option */
  dropdown?: boolean;
  /** run button: no variable, so only the "all" and "section" modes apply */
  button?: boolean;
}
//=============================================================================
/** The gear menu of a control: what runs when it changes, and control-specific options. */
export function ControlConfig({ block, editor, slider, dropdown, button }: ControlConfigProps) {
  const runMode = String(block.props.runMode ?? 'all');
  const runOn = String(block.props.runOn ?? 'change');
  const optionsVar = String(block.props.optionsVar ?? '');
  return (
    <details className="nls-cfg" contentEditable={false}>
      <summary className="nls-cfg-btn" title={t('Configure control')}>
        &#9881;
      </summary>
      <div className="nls-cfg-pop" onKeyDown={(e) => e.stopPropagation()}>
        <label className="nls-cfg-row">
          <span>{t('Run')}</span>
          <select
            value={runMode}
            onChange={(e) => editor.updateBlock(block, { props: { runMode: e.target.value } })}
          >
            <option value="all">{t('All sections')}</option>
            <option value="section">{t('Current section')}</option>
            {!button && <option value="reactive">{t('Dependent cells (reactive)')}</option>}
            {!button && <option value="nothing">{t('Nothing')}</option>}
          </select>
        </label>
        {slider && (
          <label className="nls-cfg-row">
            <span>{t('Run on')}</span>
            <select
              value={runOn}
              onChange={(e) => editor.updateBlock(block, { props: { runOn: e.target.value } })}
            >
              <option value="change">{t('While moving')}</option>
              <option value="release">{t('On release')}</option>
            </select>
          </label>
        )}
        {dropdown && (
          <label className="nls-cfg-row">
            <span>{t('Items from')}</span>
            <input
              className="nls-cfg-input"
              defaultValue={optionsVar}
              placeholder={t('variable')}
              onKeyDown={(e) => e.stopPropagation()}
              onBlur={(e) => editor.updateBlock(block, { props: { optionsVar: e.target.value } })}
            />
          </label>
        )}
      </div>
    </details>
  );
}
//=============================================================================
