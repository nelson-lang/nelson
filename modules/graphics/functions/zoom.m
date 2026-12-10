%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = zoom(varargin)
  % zoom option
  % zoom
  % zoom(factor)
  % zoom(fig, ...)
  % zoom(ax, ...)
  % z = zoom(fig)
  % z = zoom(ax)

  narginchk(0, 2);
  nargoutchk(0, 1);
  [fig, ax, args, optionPosition] = interactionModeTarget(varargin);
  % a target asked for its mode object keeps its mode as it is
  if nargout == 0 || ~isempty(args)
    if ~isempty(args) && isnumeric(args{1}) && isscalar(args{1})
      zoomAxesByFactor(fig, ax, double(args{1}));
    else
      applyOption(fig, ax, interactionModeOption(args, ...
        {'on', 'off', 'toggle', 'xon', 'yon', 'inmode', 'outmode', 'reset', 'out'}, ...
        optionPosition));
    end
  end
  if nargout > 0
    varargout{1} = ZoomObject.forFigure(fig);
  end
end
%=============================================================================
function zoomAxesByFactor(fig, ax, factor)
  if isempty(ax)
    ax = gca();
  end
  % an axes kept out of zoom by setAllowAxesZoom keeps its limits
  options = __interaction_mode__(fig, 'AxesOptions', ax);
  if options.ZoomAllowed
    modes = __interaction_mode__(fig);
    zoomByFactor(ax, factor, modes.ZoomMotion);
  end
end
%=============================================================================
function applyOption(fig, ax, option)
  switch option
    case {'on', 'off', 'toggle'}
      __interaction_mode__(fig, 'zoom', option);
    case {'xon', 'yon'}
      motions = struct('xon', 'horizontal', 'yon', 'vertical');
      __interaction_mode__(fig, 'ZoomMotion', motions.(option));
      __interaction_mode__(fig, 'zoom', 'on');
    case {'inmode', 'outmode'}
      __interaction_mode__(fig, 'ZoomDirection', option(1:end - 4));
      __interaction_mode__(fig, 'zoom', 'on');
    case 'reset'
      % the current view becomes the one zoom out returns to
      if isgraphics(ax, 'axes')
        web_figure_reference_view(ax, 'reference');
      end
    case 'out'
      if isgraphics(ax, 'axes')
        web_figure_reference_view(ax, 'restore');
      end
  end
end
%=============================================================================
