//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useState } from 'react';
import { createPortal } from 'react-dom';
import { t } from '../i18n';
import { ColorFields, FontFields, type DialogFont } from '../components/DialogFields';
import { webPrompt } from '../components/PromptHost';
import { ContextMenuPopup } from './FigureMenuBar';
import {
  editMenuAnswer,
  editMenuColorRequest,
  editMenuFontRequest,
  editMenuRequest,
  editMenuStep,
  editMenuTextRequest,
  type EditMenuAnswer,
} from './figureEditMenu';
//=============================================================================
type Ask = { kind: 'color'; property: string; color: string } | { kind: 'font'; font: DialogFont };
//=============================================================================
// The context menu of the plot edit mode, and the color and font it asks for.
export function useFigureEditMenu(
  figureAction: (request: Record<string, unknown>) => Promise<unknown>,
  closeFigure: () => void
) {
  const [menu, setMenu] = useState<{ answer: EditMenuAnswer; x: number; y: number } | null>(null);
  const [ask, setAsk] = useState<Ask | null>(null);
  const open = (
    figure: { width: number; height: number },
    rect: { left: number; top: number; width: number; height: number },
    clientX: number,
    clientY: number
  ) => {
    void figureAction(editMenuRequest(figure, rect, clientX, clientY)).then((result) => {
      const answer = editMenuAnswer(result, t);
      if (answer) setMenu({ answer, x: clientX, y: clientY });
    });
  };
  const choose = (answer: EditMenuAnswer, item: number) => {
    const step = editMenuStep(answer, item);
    if (!step) return;
    if (step.kind === 'request') void figureAction(step.request);
    else if (step.kind === 'close') closeFigure();
    else if (step.kind === 'color')
      setAsk({ kind: 'color', property: step.property, color: step.value });
    else if (step.kind === 'font')
      setAsk({
        kind: 'font',
        font: {
          family: step.value.FontName,
          size: step.value.FontSize,
          bold: step.value.FontWeight === 'bold',
          italic: step.value.FontAngle === 'italic',
        },
      });
    else
      void webPrompt(t('Edit'), step.value).then((text) => {
        if (text !== null) void figureAction(editMenuTextRequest(text));
      });
  };
  const accept = () => {
    if (ask?.kind === 'color') void figureAction(editMenuColorRequest(ask.property, ask.color));
    else if (ask?.kind === 'font') void figureAction(editMenuFontRequest(ask.font));
    setAsk(null);
  };
  const host = typeof document === 'undefined' ? null : document.querySelector('.nelson-shell');
  const element = (
    <>
      {menu ? (
        <ContextMenuPopup
          items={menu.answer.items}
          x={menu.x}
          y={menu.y}
          onSelect={(item) => choose(menu.answer, item)}
          onClose={() => setMenu(null)}
        />
      ) : null}
      {ask
        ? createPortal(
            <div className="dialog-overlay" role="presentation" onMouseDown={() => setAsk(null)}>
              <div
                className="dialog-card"
                role="dialog"
                aria-modal="true"
                aria-label={ask.kind === 'color' ? t('Color') : t('Font')}
                onMouseDown={(e) => e.stopPropagation()}
                onKeyDown={(e) => {
                  if (e.key === 'Escape') setAsk(null);
                  else if (e.key === 'Enter') accept();
                }}
              >
                <div className="dialog-card__title">
                  {ask.kind === 'color' ? t('Color') : t('Font')}
                </div>
                {ask.kind === 'color' ? (
                  <ColorFields color={ask.color} onChange={(color) => setAsk({ ...ask, color })} />
                ) : (
                  <FontFields font={ask.font} onChange={(font) => setAsk({ ...ask, font })} />
                )}
                <div className="dialog-card__buttons">
                  <button className="dialog-btn" onClick={() => setAsk(null)}>
                    {t('Cancel')}
                  </button>
                  <button className="dialog-btn dialog-btn--default" autoFocus onClick={accept}>
                    {t('OK')}
                  </button>
                </div>
              </div>
            </div>,
            host ?? document.body
          )
        : null}
    </>
  );
  return { open, element };
}
//=============================================================================
