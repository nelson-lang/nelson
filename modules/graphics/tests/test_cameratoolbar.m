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
% cameratoolbar: the camera toolbar of a figure, its modes and principal axes
f = figure('Visible', 'off');
surf(peaks(20));
ax = gca();
assert_isfalse(cameratoolbar(f, 'GetVisible'));
assert_isequal(cameratoolbar(f, 'GetMode'), '');
assert_isequal(cameratoolbar(f, 'GetCoordSys'), 'z');
h = cameratoolbar(f);
assert_isequal(h.Type, 'uitoolbar');
assert_isequal(h.Tag, 'CameraToolBar');
assert_isequal(char(h.Visible), 'on');
assert_isequal(char(h.HandleVisibility), 'off');
assert_istrue(cameratoolbar(f, 'GetVisible'));
assert_isequal(cameratoolbar(f), h);
tools = flipud(allchild(h));
tags = {'orbit', 'orbitscenelight', 'pan', 'dollyhv', 'dollyfb', 'zoom', 'roll', ...
  'x', 'y', 'z', 'none', 'togglescenelight', 'orthographic', 'perspective', 'reset', 'stopmoving'};
assert_isequal(numel(tools), numel(tags));
for k = 1:numel(tags)
  assert_isequal(tools(k).Tag, tags{k});
  assert_isequal(char(tools(k).HandleVisibility), 'off');
end
assert_isequal(tools(1).Type, 'uitoggletool');
assert_isequal(tools(1).Tooltip, 'Orbit Camera');
assert_isequal(tools(11).Tooltip, 'No Principal Axis');
assert_isequal(tools(12).Type, 'uipushtool');
assert_isequal(tools(16).Tooltip, 'Stop Camera/Light Motion');
separators = arrayfun(@(t) strcmp(char(t.Separator), 'on'), tools)';
assert_isequal(find(separators), [8 12 13 15]);
assert_isequal(char(tools(10).State), 'on');
%=============================================================================
% a mode takes the mouse of the figure and fixes the view angle
f.WindowButtonDownFcn = 'disp(1)';
cameratoolbar(f, 'SetMode', 'orbit');
assert_isequal(cameratoolbar(f, 'GetMode'), 'orbit');
assert_isequal(char(tools(1).State), 'on');
assert_isequal(char(tools(3).State), 'off');
assert_isequal(ax.CameraViewAngleMode, 'manual');
assert_isequal(class(f.WindowButtonDownFcn), 'function_handle');
cameratoolbar(f, 'SetMode', 'pan');
assert_isequal(char(tools(1).State), 'off');
assert_isequal(char(tools(3).State), 'on');
cameratoolbar(f, 'SetCoordSys', 'y');
assert_isequal(cameratoolbar(f, 'GetCoordSys'), 'y');
assert_isequal(char(tools(9).State), 'on');
assert_isequal(char(tools(10).State), 'off');
cameratoolbar(f, 'SetMode', 'nomode');
assert_isequal(cameratoolbar(f, 'GetMode'), '');
assert_isequal(f.WindowButtonDownFcn, 'disp(1)');
assert_isequal(char(tools(3).State), 'off');
%=============================================================================
% visibility
cameratoolbar(f, 'Hide');
assert_isfalse(cameratoolbar(f, 'GetVisible'));
assert_isequal(char(h.Visible), 'off');
cameratoolbar(f, 'Toggle');
assert_istrue(cameratoolbar(f, 'GetVisible'));
cameratoolbar(f, 'Show');
assert_istrue(cameratoolbar(f, 'GetVisible'));
%=============================================================================
% resets
view(ax, 30, 40);
cameratoolbar(f, 'ResetCamera');
assert_isapprox(ax.View, [-37.5 30], 1e-9);
assert_isequal(ax.CameraViewAngleMode, 'auto');
ax.CameraTarget = [1 2 3];
cameratoolbar(f, 'ResetTarget');
assert_isequal(ax.CameraTargetMode, 'auto');
cameratoolbar(f, 'ResetCameraAndSceneLight');
%=============================================================================
% the camera tools
ax.Projection = 'orthographic';
feval(tools(14).ClickedCallback, tools(14), []);
assert_isequal(ax.Projection, 'perspective');
feval(tools(13).ClickedCallback, tools(13), []);
assert_isequal(ax.Projection, 'orthographic');
feval(tools(12).ClickedCallback, tools(12), []);
lights = findobj(f, 'Type', 'light');
assert_isequal(numel(lights), 1);
assert_isequal(char(lights.Visible), 'on');
feval(tools(12).ClickedCallback, tools(12), []);
assert_isequal(char(lights.Visible), 'off');
%=============================================================================
msg = 'Unknown camera toolbar action.';
assert_checkerror('cameratoolbar(f, ''Bogus'')', msg, 'Nelson:cameratoolbar:unknownAction');
msg = 'Principal axis must be ''x'', ''y'', ''z'' or ''none''.';
assert_checkerror('cameratoolbar(f, ''SetCoordSys'', ''w'')', msg, 'Nelson:cameratoolbar:invalidCoordSys');
msg = 'Text value expected for this action.';
assert_checkerror('cameratoolbar(f, ''SetMode'', 3)', msg, 'Nelson:cameratoolbar:valueExpected');
%=============================================================================
cameratoolbar(f, 'Close');
assert_isfalse(isgraphics(h));
assert_isfalse(cameratoolbar(f, 'GetVisible'));
close(f);
%=============================================================================
% the current figure is used without a figure argument
f2 = figure('Visible', 'off');
plot(1:3);
cameratoolbar('Show');
assert_istrue(cameratoolbar('GetVisible'));
assert_isequal(numel(findall(f2, 'Type', 'uitoolbar', 'Tag', 'CameraToolBar')), 1);
close(f2);
%=============================================================================
