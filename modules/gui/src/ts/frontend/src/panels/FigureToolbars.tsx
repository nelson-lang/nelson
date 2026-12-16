//=============================================================================
// Copyright (c) 2026-present Allan CORNET (Nelson)
//=============================================================================
// This file is part of Nelson.
//=============================================================================
// LICENCE_BLOCK_BEGIN
// SPDX-License-Identifier: LGPL-3.0-or-later
// LICENCE_BLOCK_END
//=============================================================================
import type { ToolNode, ToolbarNode } from '../rpc/types';
import { DesktopIcon, isDesktopIconName } from '../components/DesktopIcon';
import { AXES_TOOLBAR_ICONS, isAxesToolbarButton } from './axesToolbarModel';
import { buttonIconUrl } from './buttonIcon';
//=============================================================================
// The figure's uitoolbar rows. A click sends the tool handle: the engine flips a
// toggle tool and runs its callbacks.
function ToolButton({
  tool,
  onSelect,
}: {
  tool: ToolNode;
  onSelect: (handle: number) => void;
}): JSX.Element {
  // the icons of the axes and camera toolbars are drawn by the page, sharp at any scale
  const named = isAxesToolbarButton(tool.iconName)
    ? AXES_TOOLBAR_ICONS[tool.iconName]
    : tool.iconName?.startsWith('camera-') && isDesktopIconName(tool.iconName)
      ? tool.iconName
      : null;
  const url = named ? null : tool.iconUrl || buttonIconUrl(tool.icon);
  return (
    <button
      type="button"
      title={tool.tooltip || undefined}
      disabled={!tool.enabled}
      aria-pressed={tool.toggle ? tool.state : undefined}
      onClick={() => onSelect(tool.handle)}
      style={{
        width: 24,
        height: 24,
        margin: '1px 1px',
        padding: 0,
        border: tool.state ? '1px solid #8a8a8a' : '1px solid transparent',
        borderRadius: 3,
        background: tool.state ? '#d6d6d6' : 'transparent',
        opacity: tool.enabled ? 1 : 0.4,
        cursor: tool.enabled ? 'pointer' : 'default',
        display: 'flex',
        alignItems: 'center',
        justifyContent: 'center',
      }}
    >
      {named ? <DesktopIcon name={named} size={16} /> : null}
      {url ? (
        <img src={url} alt="" draggable={false} style={{ maxWidth: 16, maxHeight: 16 }} />
      ) : null}
    </button>
  );
}
//=============================================================================
export function FigureToolbars({
  toolbars,
  onSelect,
}: {
  toolbars: ToolbarNode[];
  onSelect: (handle: number) => void;
}): JSX.Element {
  return (
    <div className="figure-toolbars" style={{ userSelect: 'none' }}>
      {toolbars.map((bar) => (
        <div
          key={bar.handle}
          className="figure-toolbar"
          style={{
            display: 'flex',
            alignItems: 'center',
            minHeight: 26,
            padding: '0 2px',
            background: bar.background ?? '#f5f5f5',
            borderBottom: '1px solid #d0d0d0',
          }}
        >
          {bar.tools.map((tool) => (
            <span key={tool.handle} style={{ display: 'flex', alignItems: 'center' }}>
              {tool.separator ? (
                <span style={{ width: 1, height: 18, margin: '0 3px', background: '#b8b8b8' }} />
              ) : null}
              <ToolButton tool={tool} onSelect={onSelect} />
            </span>
          ))}
        </div>
      ))}
    </div>
  );
}
//=============================================================================
