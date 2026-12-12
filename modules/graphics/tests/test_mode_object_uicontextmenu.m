%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% UIContextMenu: hidden older name of the ContextMenu of the mode objects
f = figure('Visible', 'off');
objs = {zoom(f), pan(f), rotate3d(f)};
for k = 1:numel(objs)
  o = objs{k};
  assert_isfalse(any(strcmp(properties(o), 'UIContextMenu')));
  assert_istrue(any(strcmp(properties(o), 'ContextMenu')));
  assert_istrue(isprop(o, 'UIContextMenu'));
  assert_isequal(class(o.UIContextMenu), 'double');
  assert_istrue(isempty(o.UIContextMenu));
  cm = uicontextmenu(f);
  o.UIContextMenu = cm;
  assert_isequal(o.ContextMenu, cm);
  cm2 = uicontextmenu(f);
  o.ContextMenu = cm2;
  assert_isequal(o.UIContextMenu, cm2);
  assert_checkerror('o.UIContextMenu = 5;', _('ContextMenu must be a context menu or [].'), ...
    'Nelson:graphics:invalidModeContextMenu');
  assert_checkerror('o.ContextMenu = uimenu(f);', _('ContextMenu must be a context menu or [].'));
  o.UIContextMenu = [];
  assert_istrue(isempty(o.ContextMenu));
end
close(f);
%=============================================================================
