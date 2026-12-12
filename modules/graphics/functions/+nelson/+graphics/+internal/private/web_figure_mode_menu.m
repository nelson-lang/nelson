%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function response = web_figure_mode_menu(f, request)
  % A right click of the page in the zoom, pan or rotation mode ('modemenu'):
  % 'inverse' when the zoom has RightClickAction 'InverseZoom', the items of
  % the ContextMenu of the mode object when it has one, nothing for the menu of
  % the mode itself. 'modemotion' sets the Motion of the zoom or pan mode from
  % that menu.
  names = struct('zoom', 'ZoomObject', 'pan', 'PanObject', 'rotate', 'RotateObject');
  response = '{}';
  if ~isfield(names, request.mode)
    return;
  end
  if strcmp(request.action, 'modemotion')
    manager = nelson.graphics.internal.figureModeObject(f, names.(request.mode), str2func(names.(request.mode)));
    manager.Motion = request.motion;
    return;
  end
  if ~isappdata(f, names.(request.mode))
    return;
  end
  manager = getappdata(f, names.(request.mode));
  if strcmp(request.mode, 'zoom') && strcmpi(char(manager.RightClickAction), 'InverseZoom')
    response = jsonencode(struct('inverse', true));
    return;
  end
  menu = manager.ContextMenu;
  if ~isempty(menu) && isscalar(menu) && isgraphics(menu, 'uicontextmenu')
    response = jsonencode(struct('menuHandle', nelson.graphics.internal.webGraphicsHandle(menu, 'number'), ...
      'items', {menuItemsOf(menu)}));
  end
end
%=============================================================================
