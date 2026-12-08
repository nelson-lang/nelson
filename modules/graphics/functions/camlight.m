%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = camlight(varargin)
  nargoutchk(0, 1);
  inputArguments = convertStringToCharArgs(varargin);
  [ax, h, mode, az, el, style] = parseCamlightInputs(inputArguments);
  if strcmp(mode, 'left')
    az = -30; el = 30;
  elseif strcmp(mode, 'right')
    az = 30; el = 30;
  elseif strcmp(mode, 'headlight')
    az = 0; el = 0;
  elseif ~strcmp(mode, 'angle')
    error('Nelson:graphics:invalidInputArguments', 'Invalid input arguments.');
  end
  % camlight turns the camera position about the target, in the axes
  % scaled by DataAspectRatio: first by el about the camera right axis,
  % then by az about the camera up axis. A local light sits at that
  % position; an infinite light points along the unit direction to it.
  pos = camlightPosition(ax, az, el, strcmp(style, 'infinite'));
  if isempty(h)
    h = light(ax, 'Position', pos, 'Style', style);
  else
    set(h, 'Position', pos, 'Style', style);
  end
  if nargout > 0
    varargout{1} = h;
  end
end
%=============================================================================
function pos = camlightPosition(ax, az, el, infinite)
  [aspect, ~, tgt, offset, up] = camScaledFrame(ax);
  right = cross(-offset, up);
  turned = camRotateVector(offset, right, -el);
  turned = camRotateVector(turned, camOrthoUnit(up, offset), az) .* aspect;
  if infinite
    pos = turned / norm(turned);
  else
    pos = tgt + turned;
  end
end
%=============================================================================
function [ax, h, mode, az, el, style] = parseCamlightInputs(args)
  ax = gca();
  h = [];
  mode = 'right';
  az = 0;
  el = 0;
  style = 'local';
  if ~isempty(args) && isscalar(args{1}) && isgraphics(args{1}, 'axes')
    ax = args{1};
    args = args(2:end);
  elseif ~isempty(args) && isscalar(args{1}) && isgraphics(args{1}, 'light')
    h = args{1};
    ax = ancestor(h, 'axes');
    args = args(2:end);
  end
  % An optional trailing 'local' or 'infinite' selects the light style.
  if ~isempty(args) && ischar(args{end}) && any(strcmpi(args{end}, {'local', 'infinite'}))
    style = lower(args{end});
    args = args(1:end - 1);
  end
  if ~isempty(args)
    if length(args) == 1 && ischar(args{1})
      mode = lower(args{1});
    elseif length(args) == 2 && isnumeric(args{1}) && isscalar(args{1}) ...
        && isnumeric(args{2}) && isscalar(args{2})
      az = args{1};
      el = args{2};
      mode = 'angle';
    else
      error('Nelson:graphics:invalidInputArguments', 'Invalid input arguments.');
    end
  end
end
%=============================================================================
