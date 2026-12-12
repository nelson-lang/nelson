%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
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
f = figure('Visible', 'off');
ax = axes(f);
plot(ax, 1:10);
addToolbarExplorationButtons(f);
tools = findall(f, 'Type', 'uitoggletool');
asserts.isequal(get(tools, 'Tag'), {'Exploration.Brushing'; 'Exploration.DataCursor'; ...
  'Exploration.Rotate'; 'Exploration.Pan'; 'Exploration.ZoomOut'; 'Exploration.ZoomIn'});
% hidden handles
asserts.istrue(isempty(findobj(f, 'Type', 'uitoggletool')));
% twice adds nothing
addToolbarExplorationButtons(f);
asserts.isequal(numel(findall(f, 'Type', 'uitoggletool')), 6);
%=============================================================================
% the icons are drawn by the figure window
list = jsondecode(nelson.graphics.internal.webDisplayList(f));
icons = {list.toolbars.tools.iconName};
asserts.isequal(icons, {'zoomin', 'zoomout', 'pan', 'rotate', 'datacursor', 'brush'});
%=============================================================================
% a click turns the mode on, the mode of the figure shows in the tools
zoomOut = findall(f, 'Tag', 'Exploration.ZoomOut');
nelson.graphics.internal.webUicontrolAction(zoomOut, 1);
drawnow();
z = zoom(f);
asserts.isequal(char(z.Enable), 'on');
asserts.isequal(z.Direction, 'out');
pan(f, 'on');
nelson.graphics.internal.webDisplayList(f);
asserts.isequal(char(zoomOut.State), 'off');
asserts.isequal(char(findall(f, 'Tag', 'Exploration.Pan').State), 'on');
panTool = findall(f, 'Tag', 'Exploration.Pan');
nelson.graphics.internal.webUicontrolAction(panTool, 1);
drawnow();
p = pan(f);
asserts.isequal(char(p.Enable), 'off');
brushTool = findall(f, 'Tag', 'Exploration.Brushing');
nelson.graphics.internal.webUicontrolAction(brushTool, 1);
drawnow();
b = brush(f);
asserts.isequal(char(b.Enable), 'on');
brush(f, 'off');
%=============================================================================
removeToolbarExplorationButtons(f);
asserts.istrue(isempty(findall(f, 'Type', 'uitoggletool')));
asserts.istrue(isempty(findall(f, 'Type', 'uitoolbar')));
% a toolbar of the user keeps its other tools
tb = uitoolbar(f);
uipushtool(tb);
addToolbarExplorationButtons(f);
removeToolbarExplorationButtons(f);
asserts.isequal(numel(findall(f, 'Type', 'uitoolbar')), 1);
asserts.isequal(numel(allchild(tb)), 1);
%=============================================================================
id = '';
try
  addToolbarExplorationButtons(ax);
catch ex
  id = ex.identifier;
end
asserts.isequal(id, 'Nelson:graphics:expectedFigure');
close(f);
%=============================================================================
