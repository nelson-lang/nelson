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
close all
%=============================================================================
f = figure('Visible', 'off');
ax = axes('Parent', f);
tb = axtoolbar();
asserts.isequal(tb, ax.Toolbar);
asserts.isequal(tb.Type, 'axestoolbar');
asserts.isequal(char(tb.Visible), 'on');
%=============================================================================
axtoolbar('visible', 'off');
asserts.isequal(char(ax.Toolbar.Visible), 'off');
axtoolbar(ax, 'Visible', 'on');
asserts.isequal(char(ax.Toolbar.Visible), 'on');
%=============================================================================
[tb, btns] = axtoolbar(ax, {'zoomin', 'pan'}, 'Tag', 'moon');
asserts.isequal(tb, ax.Toolbar);
asserts.isequal(tb.Tag, 'moon');
asserts.isequal(size(btns), [2 1]);
asserts.isequal(get(btns, 'Tag'), {'zoomin'; 'pan'});
tb = axtoolbar('default');
asserts.isequal(tb, ax.Toolbar);
tb = axtoolbar(ax, ["export", "restoreview"]);
asserts.isequal(tb, ax.Toolbar);
%=============================================================================
ax2 = axes('Parent', f);
tb2 = axtoolbar(ax2, 'Visible', 'off');
asserts.isequal(tb2, ax2.Toolbar);
asserts.isequal(char(ax2.Toolbar.Visible), 'off');
asserts.isequal(char(ax.Toolbar.Visible), 'on');
%=============================================================================
id = '';
try
  axtoolbar(ax, 42);
catch ex
  id = ex.identifier;
end
asserts.isequal(id, 'Nelson:graphics:invalidToolbarButtons');
id = '';
try
  axtoolbar(ax, {'pan', 'fly'});
catch ex
  id = ex.identifier;
end
asserts.isequal(id, 'Nelson:graphics:unknownToolbarButton');
% zoom names two buttons
id = '';
try
  axtoolbar(ax, 'zoom');
catch ex
  id = ex.identifier;
end
asserts.isequal(id, 'Nelson:graphics:ambiguousToolbarButton');
%=============================================================================
ax.Toolbar = [];
id = '';
try
  axtoolbar(ax);
catch ex
  id = ex.identifier;
end
asserts.isequal(id, 'Nelson:graphics:noAxesToolbar');
reset(ax);
asserts.isequal(axtoolbar(ax), ax.Toolbar);
%=============================================================================
% the chosen buttons, in display order, reach the toolbar of the figure window
close(f);
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, 1:3);
list = jsondecode(__web_display_list__(f));
asserts.isfalse(isfield(list.rotatableAxes, 'toolbar'));
[tb, btns] = axtoolbar(ax, {'zoomin', 'pan', 'restoreview'});
asserts.isequal(get(tb.Children, 'Tag'), {'pan'; 'zoomin'; 'restoreview'});
asserts.isequal(get(btns, 'Tag'), {'restoreview'; 'zoomin'; 'pan'});
asserts.isequal(get(btns, 'Type'), {'toolbarpushbutton'; 'toolbarstatebutton'; 'toolbarstatebutton'});
asserts.isequal(get(btns, 'Tooltip'), {'Restore view'; 'Zoom in'; 'Pan'});
asserts.isequal(btns(1).Icon, 'restoreview');
asserts.isfalse(ismember('ToolbarAction', properties(btns(1))));
asserts.isfalse(ismember('DefaultToolbar', properties(tb)));
list = jsondecode(__web_display_list__(f));
% push buttons carry no value: the entries decode as a cell
shown = list.rotatableAxes.toolbar;
field = @(name) cellfun(@(e) e.(name), shown, 'UniformOutput', false)';
asserts.isequal(field('builtin'), {'pan', 'zoomin', 'restoreview'});
asserts.isequal(field('kind'), {'state', 'state', 'push'});
asserts.isequal(field('iconName'), {'pan', 'zoomin', 'restoreview'});
asserts.isequal(field('tooltip'), {'Pan', 'Zoom in', 'Restore view'});
asserts.isequal(shown{1}.handle, __web_graphics_handle__(tb.Children(1), 'number'));
asserts.isfalse(shown{1}.value);
% a new button goes first
c = axtoolbarbtn(tb, 'push', 'Tooltip', 'Mine');
asserts.isequal(tb.Children(1), c);
% the buttons go once replaced
axtoolbar(ax, {'zoomin', 'zoomout'});
asserts.isfalse(isgraphics(c));
asserts.isequal(get(tb.Children, 'Tag'), {'zoomin'; 'zoomout'});
[~, btns] = axtoolbar(ax, 'default');
asserts.isequal(get(btns, 'Tag'), {'restoreview'; 'zoomout'; 'zoomin'; 'pan'; 'rotate'; ...
  'datacursor'; 'brush'; 'export'});
list = jsondecode(__web_display_list__(f));
asserts.isequal(numel(list.rotatableAxes.toolbar), 8);
% a callback of the user takes a mode button from the figure window
btns(4).ValueChangedFcn = @(s, e) disp(e.Value);
list = jsondecode(__web_display_list__(f));
asserts.isfalse(isfield(list.rotatableAxes.toolbar{5}, 'builtin'));
% a hidden toolbar, or none, shows nothing
tb.Visible = 'off';
list = jsondecode(__web_display_list__(f));
asserts.isfalse(list.rotatableAxes.toolbar);
tb.Visible = 'on';
ax.Toolbar = [];
list = jsondecode(__web_display_list__(f));
asserts.isfalse(list.rotatableAxes.toolbar);
%=============================================================================
close(f);
%=============================================================================
