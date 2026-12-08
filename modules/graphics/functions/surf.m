%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = surf(varargin)
  narginchk(1, 1000);
  nargoutchk(0, 1);

  inputArguments = convertStringToCharArgs(varargin);
  validateSurfacePropertySyntax(inputArguments);
  nbInputArguments = length(inputArguments);
  if (nargout == 0 && nbInputArguments >= 4 && ~ischar(inputArguments{1}))
    go = gca();
    if strcmp(lower(go.NextPlot), 'replace') && ~isempty(go.Children)
      children = go.Children;
      surfaceHandle = [];
      for k = 1:numel(children)
        if isgraphics(children(k), 'surface')
          surfaceHandle = children(k);
          break;
        end
      end
      if ~isempty(surfaceHandle)
        firstString = find(cellfun('isclass', inputArguments, 'char'), 1);
        if isempty(firstString)
          firstString = nbInputArguments + 1;
        end
        if (firstString == 5)
          set(surfaceHandle, 'XData', inputArguments{1}, 'YData', inputArguments{2}, ...
            'ZData', inputArguments{3}, 'CData', inputArguments{4}, inputArguments{5:end});
          return
        end
      end
    end
  end
  if (nbInputArguments >= 2) && (length(inputArguments{1}) == 1) && isgraphics(inputArguments{1}, 'axes')
    go = newplotTarget(inputArguments{1}(1));
  else
    go = newplotTarget(graphicsParentProperty(inputArguments));
  end
  ax = go;
  if isgraphics(go, 'hggroup') || isgraphics(go, 'hgtransform')
    ax = ancestor(go, 'axes');
  end
  nextplot = ax.NextPlot;

  h = surfaceCreate(inputArguments{:});

  if strcmp(nextplot, 'replaceall') || strcmp(nextplot, 'replace')
    view(ax, 3);
    grid(ax, 'on');
    box(ax, 'off');
  elseif strcmp(nextplot, 'replacechildren')
    view(ax, 3);
    box(ax, 'off');
  end

  if nargout > 0
    varargout{1} = h;
  end
end
%=============================================================================
