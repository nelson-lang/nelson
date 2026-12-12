%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function response = web_figure_object_menu(f, request)
  % The context menu a right click at (x, y), in the pixels of the drawn figure from
  % the bottom left, opens: that of the object under the point, else of the first
  % object holding it that has one, up to the figure. The answer is a JSON text,
  % {"menu":{"menuHandle","objectHandle","items"}}, or {"menu":null} without a menu.
  % With objectHandle, the menu of that object (a data tip the page found).
  if isfield(request, 'objectHandle')
    object = nelson.graphics.internal.webGraphicsHandle(request.objectHandle, 'object');
    if ~isgraphics(object) || ~isequal(ancestor(object, 'figure'), f)
      object = [];
    end
  else
    object = hittest(f, [request.x, request.y]);
  end
  while ~isempty(object) && isgraphics(object) && ~isgraphics(object, 'root')
    menu = [];
    if isprop(object, 'ContextMenu')
      menu = get(object, 'ContextMenu');
    end
    if ~isempty(menu) && isgraphics(menu)
      if any(strcmp(menu.Tag, {'defaultlegendcontextmenu', 'defaultContextMenu', ...
          'DataCursorModeContextMenu'}))
        % the default menus mark the current values of the object
        nelson.graphics.internal.defaultContextMenuAction(menu, 'open', object);
      end
      response = sprintf('{"menu":{"menuHandle":%d,"objectHandle":%d,"items":%s}}', ...
        nelson.graphics.internal.webGraphicsHandle(menu, ...
          'number'), nelson.graphics.internal.webGraphicsHandle(object, 'number'), ...
        nelson.graphics.internal.webContextMenu(object));
      return;
    end
    if isgraphics(object, 'figure')
      break;
    end
    object = get(object, 'Parent');
  end
  response = '{"menu":null}';
end
