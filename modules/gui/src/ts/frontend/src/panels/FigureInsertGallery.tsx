//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import { useCallback, useEffect, useState } from 'react';
import { t } from '../i18n';
import { insertGallerySections } from './insertGalleryModel';
import type { AnnotationItem, InsertItem, InsertState } from './insertGalleryModel';
//=============================================================================
interface Props {
  // what the selected axes shows, read when the gallery opens
  loadState: () => Promise<InsertState | null>;
  // a label, a toggle or a light; labels then open for editing
  insert: (item: string) => Promise<void>;
  // arms the drawing of an annotation on the figure
  annotate: (item: AnnotationItem) => void;
  close: () => void;
}
//=============================================================================
// The gallery stays open on a toggle, which shows its new state, and closes on
// what needs the figure next: a label to type, an annotation to draw.
export function FigureInsertGallery(props: Props): JSX.Element {
  const { loadState } = props;
  const [state, setState] = useState<InsertState | null>(null);
  const [loaded, setLoaded] = useState(false);
  const reload = useCallback(
    () =>
      loadState()
        .then((next) => setState(next))
        .catch(() => setState(null))
        .finally(() => setLoaded(true)),
    [loadState]
  );
  useEffect(() => {
    void reload();
  }, [reload]);
  const choose = (item: InsertItem) => {
    if (item.kind === 'annotation') {
      props.close();
      props.annotate(item.id as AnnotationItem);
    } else if (item.kind === 'label') {
      props.close();
      void props.insert(item.id);
    } else void props.insert(item.id).then(reload);
  };
  return (
    <div
      className="figure-workspace-menu figure-insert-gallery"
      role="dialog"
      aria-label={t('Insert')}
      aria-busy={!loaded}
    >
      {insertGallerySections(state).map((section) => (
        <section key={section.id} className="figure-insert-section" aria-label={t(section.label)}>
          <h4>{t(section.label)}</h4>
          <div className="figure-insert-items">
            {section.items.map((item) => {
              const label = t(item.label);
              return (
                <button
                  key={item.id}
                  className="figure-insert-item"
                  data-item={item.id}
                  aria-label={label}
                  title={label}
                  aria-pressed={item.kind === 'toggle' ? item.on : undefined}
                  disabled={!loaded}
                  onClick={() => choose(item)}
                >
                  <InsertThumbnail id={item.id} />
                  <span>{label}</span>
                  {item.kind === 'label' && item.on && (
                    <span className="figure-insert-present" aria-hidden="true">
                      ✓
                    </span>
                  )}
                </button>
              );
            })}
          </div>
        </section>
      ))}
      {loaded && !state?.kind && (
        <span className="figure-workspace-muted">{t('Select an axes for labels and grids.')}</span>
      )}
    </div>
  );
}
//=============================================================================
// A small picture of what the item adds.
function InsertThumbnail({ id }: { id: string }): JSX.Element {
  const frame = <rect x="5" y="7" width="22" height="18" rx="1" />;
  const shapes: Record<string, JSX.Element> = {
    title: (
      <>
        {frame}
        <path d="M10 3.5h12" strokeWidth="2.4" />
      </>
    ),
    subtitle: (
      <>
        {frame}
        <path d="M10 3h12M12 5.4h8" strokeWidth="1.2" />
      </>
    ),
    xlabel: (
      <>
        <rect x="6" y="3" width="22" height="19" rx="1" />
        <path d="M12 28h10" strokeWidth="2.4" />
      </>
    ),
    ylabel: (
      <>
        <rect x="7" y="4" width="22" height="20" rx="1" />
        <path d="M3 10v10" strokeWidth="2.4" />
      </>
    ),
    zlabel: (
      <>
        <path d="M9 24V8M9 24l13 4M9 24l14-6" />
        <path d="M4 11v9" strokeWidth="2.4" />
      </>
    ),
    legend: (
      <>
        {frame}
        <rect x="15" y="10" width="10" height="8" />
        <path d="M16.5 12.5h3M16.5 15.5h3" />
      </>
    ),
    colorbar: (
      <>
        <rect x="4" y="7" width="18" height="18" rx="1" />
        <rect x="24" y="7" width="4" height="18" className="figure-insert-filled" />
      </>
    ),
    grid: (
      <>
        {frame}
        <path d="M5 13h22M5 19h22M12 7v18M19.5 7v18" className="figure-insert-light" />
      </>
    ),
    xgrid: (
      <>
        {frame}
        <path d="M12 7v18M19.5 7v18" className="figure-insert-light" />
      </>
    ),
    ygrid: (
      <>
        {frame}
        <path d="M5 13h22M5 19h22" className="figure-insert-light" />
      </>
    ),
    zgrid: (
      <>
        <path d="M9 24V6M9 24l17 0" />
        <path d="M9 12h17M9 18h17" className="figure-insert-light" />
      </>
    ),
    rgrid: (
      <>
        <circle cx="16" cy="16" r="11" />
        <circle cx="16" cy="16" r="6" className="figure-insert-light" />
      </>
    ),
    thetagrid: (
      <>
        <circle cx="16" cy="16" r="11" />
        <path
          d="M5 16h22M16 5v22M8.2 8.2l15.6 15.6M23.8 8.2 8.2 23.8"
          className="figure-insert-light"
        />
      </>
    ),
    textarrow: (
      <>
        <path d="M6 24 20 12M20 12l-5.5 1M20 12l-1 5.5" />
        <path d="M17 6h11" strokeWidth="2.2" />
      </>
    ),
    arrow: <path d="M5 26 26 6M26 6l-7 1.5M26 6l-1.5 7" />,
    doublearrow: <path d="M6 26 26 6M26 6l-7 1.5M26 6l-1.5 7M6 26l7-1.5M6 26l1.5-7" />,
    line: <path d="M5 26 27 6" />,
    textbox: (
      <>
        <rect x="4" y="8" width="24" height="16" />
        <path d="M8 14h16M8 18.5h10" />
      </>
    ),
    rectangle: <rect x="5" y="8" width="22" height="16" />,
    ellipse: <ellipse cx="16" cy="16" rx="11" ry="8" />,
    light: (
      <>
        <circle cx="16" cy="13" r="6" />
        <path d="M13 22h6M14 25.5h4M16 3v2.5M7 13H4.5M27.5 13H25M9.5 6.5l-1.7-1.7M22.5 6.5l1.7-1.7" />
      </>
    ),
  };
  return (
    <svg className="figure-insert-thumbnail" viewBox="0 0 32 32" aria-hidden="true">
      {shapes[id]}
    </svg>
  );
}
//=============================================================================
