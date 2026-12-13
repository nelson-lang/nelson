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
asserts.isequal(f.ToolBar, 'auto');
f.ToolBar = 'none';
asserts.isequal(f.ToolBar, 'none');
drawnow();
pause(0.1);
f.ToolBar = 'figure';
asserts.isequal(f.ToolBar, 'figure');
drawnow();
pause(0.1);
f.ToolBar = 'auto';
asserts.isequal(f.ToolBar, 'auto');
%=============================================================================
% 'auto' is kept when MenuBar changes: only what the window shows follows it
f.MenuBar = 'none';
drawnow();
asserts.isequal(f.ToolBar, 'auto');
f.MenuBar = 'figure';
drawnow();
asserts.isequal(f.ToolBar, 'auto');
close(f);
%=============================================================================
f = figure('Visible', 'off', 'ToolBar', 'figure', 'MenuBar', 'none');
asserts.isequal(f.ToolBar, 'figure');
asserts.isequal(f.MenuBar, 'none');
asserts.checkerror('set(f, ''ToolBar'', ''on'');', ...
  graphicsPropertyErrorMessage('ToolBar', 'Nelson:graphics:illegalSelection'));
asserts.isequal(f.ToolBar, 'figure');
close(f);
%=============================================================================
