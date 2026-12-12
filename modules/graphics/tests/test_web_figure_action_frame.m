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
% The 'frame' action returns the whole frame of a figure, every buffer included: a page
% that draws a picture itself needs nothing it received before.
f = figure('Visible', 'off');
surf(peaks(12));
handle = nelson.graphics.internal.webGraphicsHandle(f, 'number');
% A first frame makes the engine believe the page holds the geometry.
nelson.graphics.internal.webDisplayList(f, false);
reply = jsondecode(nelson.graphics.internal.webFigureAction(handle, '{"action":"frame"}'));
assert_istrue(isfield(reply, 'displayList'));
frame = reply.displayList;
assert_istrue(numel(frame.primitives) > 0);
grid = frame.surfaceGrids(1);
assert_istrue(isfield(grid.z, 'base64'));
assert_istrue(isfield(grid.colormap, 'base64'));
close(f);
%=============================================================================
% A figure without axes has a frame too.
f = figure('Visible', 'off');
reply = jsondecode(nelson.graphics.internal.webFigureAction(nelson.graphics.internal.webGraphicsHandle(f, 'number'), ...
  '{"action":"frame"}'));
assert_istrue(isfield(reply, 'displayList'));
close(f);
%=============================================================================
