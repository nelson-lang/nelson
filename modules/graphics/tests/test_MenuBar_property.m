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
f = figure();
asserts.isequal(f.MenuBar, 'figure');
f.MenuBar = 'none';
drawnow();
pause(0.1);
asserts.isequal(f.MenuBar, 'none');
drawnow();
pause(0.1);
%=============================================================================
% the default menus leave with the bar and come back with it
asserts.istrue(isempty(findall(f, 'Tag', 'figMenuFile')));
f.MenuBar = 'figure';
drawnow();
asserts.isequal(f.MenuBar, 'figure');
asserts.isequal(numel(findall(f, 'Tag', 'figMenuFile')), 1);
close(f);
%=============================================================================
% the drawing area keeps its size whatever bars the window shows
position = [100 100 420 300];
f = figure('Visible', 'off', 'Position', position);
f.MenuBar = 'none';
drawnow();
asserts.isequal(f.Position, position);
asserts.isequal(f.InnerPosition, position);
asserts.isequal(f.OuterPosition, position);
f.ToolBar = 'figure';
drawnow();
asserts.isequal(f.Position, position);
f.MenuBar = 'figure';
f.ToolBar = 'none';
drawnow();
asserts.isequal(f.Position, position);
asserts.isequal(f.InnerPosition, position);
asserts.isequal(f.OuterPosition, position);
asserts.checkerror('set(f, ''MenuBar'', ''on'');', ...
  graphicsPropertyErrorMessage('MenuBar', 'Nelson:graphics:illegalSelection'));
close(f);
%=============================================================================
