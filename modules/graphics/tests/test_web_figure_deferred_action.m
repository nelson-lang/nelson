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
f = figure('Visible', 'off');
plot(1:5); old = gca();
handle = nelson.graphics.internal.webGraphicsHandle(f, 'number');
request = struct('action', 'view', 'axesHandle', nelson.graphics.internal.webGraphicsHandle(old, 'number'), ...
  'azimuth', 10, 'elevation', 20, 'historyGroup', 'old-gesture');
close(f);
nelson.graphics.internal.webFigureDeferredAction(handle, jsonencode(request));
f = figure('Visible', 'off');
line = plot(1:5); ax = gca(); before = ax.View;
request.axesHandle = nelson.graphics.internal.webGraphicsHandle(line, 'number');
nelson.graphics.internal.webFigureDeferredAction(handle, jsonencode(request));
asserts.isequal(ax.View, before);
other = figure('Visible', 'off');
plot(1:5);
request.axesHandle = nelson.graphics.internal.webGraphicsHandle(gca(), 'number');
nelson.graphics.internal.webFigureDeferredAction(handle, jsonencode(request));
asserts.isequal(ax.View, before);
close(other);
handle = nelson.graphics.internal.webGraphicsHandle(f, 'number');
request.axesHandle = nelson.graphics.internal.webGraphicsHandle(ax, 'number');
nelson.graphics.internal.webFigureDeferredAction(handle, jsonencode(request));
asserts.isequal(ax.View, [10 20]);
request = struct('action', 'zoom', 'axesHandle', request.axesHandle, 'factor', 0);
failed = false;
try
  nelson.graphics.internal.webFigureDeferredAction(handle, jsonencode(request));
catch
  failed = true;
end
asserts.istrue(failed);
close(f);
