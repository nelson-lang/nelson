%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function items = menuItemsOf(parent)
  % The uimenu children of a menu as the page reads them, in creation order:
  % handle, text, and separator, checked, disabled, hasCallback and children
  % when they apply.
  children = flip(findobj(allchild(parent), 'flat', 'Type', 'uimenu'));
  items = cell(1, numel(children));
  for k = 1:numel(children)
    menu = children(k);
    item = struct('handle', nelson.graphics.internal.webGraphicsHandle(menu, 'number'), 'text', char(menu.Text));
    if strcmp(char(menu.Separator), 'on')
      item.separator = true;
    end
    if strcmp(char(menu.Checked), 'on')
      item.checked = true;
    end
    if ~strcmp(char(menu.Enable), 'on')
      item.disabled = true;
    end
    if ~isempty(menu.MenuSelectedFcn)
      item.hasCallback = true;
    end
    sub = menuItemsOf(menu);
    if ~isempty(sub)
      item.children = sub;
    end
    items{k} = item;
  end
end
%=============================================================================
