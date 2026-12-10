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
  object = hittest(f, [request.x, request.y]);
  while ~isempty(object) && isgraphics(object) && ~isgraphics(object, 'root')
    menu = [];
    if isprop(object, 'ContextMenu')
      menu = get(object, 'ContextMenu');
    end
    if ~isempty(menu) && isgraphics(menu)
      response = sprintf('{"menu":{"menuHandle":%d,"objectHandle":%d,"items":%s}}', ...
        __web_graphics_handle__(menu, 'number'), __web_graphics_handle__(object, 'number'), ...
        __web_context_menu__(object));
      return;
    end
    if isgraphics(object, 'figure')
      break;
    end
    object = get(object, 'Parent');
  end
  response = '{"menu":null}';
end
