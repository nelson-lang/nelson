%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function webFigureDeferredAction(handle, encoded)
  request = jsondecode(encoded);
  try
    f = nelson.graphics.internal.webGraphicsHandle(handle, 'object');
    if ~isgraphics(f, 'figure')
      return;
    end
    for name = {'axesHandle', 'objectHandle'}
      if isfield(request, name{1}) && request.(name{1}) > 0
        target = nelson.graphics.internal.webGraphicsHandle(request.(name{1}), 'object');
        if strcmp(name{1}, 'axesHandle') && ~isgraphics(target, 'axes')
          return;
        end
        if ~isgraphics(target) || ~isequal(ancestor(target, 'figure'), f)
          return;
        end
      end
    end
  catch
    return;
  end
  nelson.graphics.internal.webFigureAction(handle, encoded, false);
end
