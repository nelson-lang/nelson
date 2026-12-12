%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = orient(varargin)
  narginchk(0, 2);
  nargoutchk(0, 1);
  [fig, args] = orientTarget(convertStringToCharArgs(varargin));
  if isempty(args)
    varargout{1} = currentOrientation(fig);
    return
  end
  orientation = args{1};
  if ~(ischar(orientation) && any(strcmpi(orientation, {'portrait', 'landscape', 'tall'})))
    error('Nelson:orient:invalidOrientation', ...
      'Orientation must be ''portrait'', ''landscape'' or ''tall''.');
  end
  setOrientation(fig, lower(orientation));
  if nargout == 1
    varargout{1} = currentOrientation(fig);
  end
end
%=============================================================================
function [fig, args] = orientTarget(args)
  if isempty(args) || ischar(args{1})
    if numel(args) > 1
      error('Nelson:narginchk:tooManyInputs', 'Too many input arguments.');
    end
    fig = gcf();
    return
  end
  fig = args{1};
  args = args(2:end);
  if ~(isscalar(fig) && isgraphics(fig, 'figure'))
    error('Nelson:orient:invalidFigure', 'First argument must be a figure.');
  end
end
%=============================================================================
function setOrientation(fig, orientation)
  % the margins are a quarter of an inch: the page is set in inches
  units = fig.PaperUnits;
  fig.PaperUnits = 'inches';
  restore = onCleanup(@() set(fig, 'PaperUnits', units));
  switch orientation
    case 'landscape'
      fig.PaperOrientation = 'landscape';
      if strcmp(fig.PaperPositionMode, 'manual')
        fig.PaperPosition = [0.25, 0.25, fig.PaperSize - 0.5];
      end
    case 'portrait'
      fig.PaperOrientation = 'portrait';
      if strcmp(fig.PaperPositionMode, 'manual')
        fig.PaperPosition = [0.25, 2.5, 8, 6];
      end
    case 'tall'
      fig.PaperOrientation = 'portrait';
      fig.PaperPosition = [0.25, 0.25, fig.PaperSize - 0.5];
  end
end
%=============================================================================
function orientation = currentOrientation(fig)
  % 'tall': a portrait page filled up to its quarter-inch margins
  orientation = fig.PaperOrientation;
  if ~strcmp(orientation, 'portrait') || ~strcmp(fig.PaperPositionMode, 'manual')
    return
  end
  units = fig.PaperUnits;
  fig.PaperUnits = 'inches';
  position = fig.PaperPosition;
  paperSize = fig.PaperSize;
  fig.PaperUnits = units;
  if all(abs(position - [0.25, 0.25, paperSize - 0.5]) < 1e-9)
    orientation = 'tall';
  end
end
%=============================================================================
