%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Property-inspector payload for one object: its full property model plus the
% figure object-browser tree. objectHandle == 0 inspects the figure itself.
% Public so the Qt figure window can evaluate it directly (like
% nelson.graphics.internal.webFigureStateFull), keeping the inspector off the nelson.graphics.internal.webFigureAction
% macro path that interactive animation must not touch.
%=============================================================================
function out = webFigureInspect(handle, objectHandle)
  if nargin < 2
    objectHandle = 0;
  end
  f = nelson.graphics.internal.webGraphicsHandle(handle, 'object');
  if ~isgraphics(f, 'figure')
    error('Nelson:graphics:expectedFigure', 'Figure object expected.');
  end
  if objectHandle ~= 0
    object = nelson.graphics.internal.webGraphicsHandle(objectHandle, 'object');
    if ~isgraphics(object) || ~(isequal(object, f) || isequal(ancestor(object, 'figure'), f))
      error('Nelson:graphics:invalidTarget', 'Object belongs to another figure.');
    end
  else
    object = f;
  end
  out = struct('model', graphicsInspectorModel(object), ...
    'tree', graphicsHierarchy(f));
end
%=============================================================================
