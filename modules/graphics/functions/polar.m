%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = polar(varargin)
  % polar(theta, rho), polar(theta, rho, spec), polar(rho), polar(ax, ...):
  % lines in polar coordinates over a polar grid drawn in a cartesian axes
  nargoutchk(0, 1);
  args = convertStringToCharArgs(varargin);
  [parent, args] = graphicsParseParent(args);
  [theta, rho, lineArguments] = polarArguments(args);
  if isempty(parent)
    ax = newplot();
  else
    ax = newplot(parent);
  end
  holdState = ishold(ax);
  if ~holdState
    hold(ax, 'on');
    finiteRadii = abs(rho(isfinite(rho)));
    legacyPolarGrid(ax, max(finiteRadii(:)));
  end
  h = plot(ax, rho .* cos(theta), rho .* sin(theta), lineArguments{:});
  if ~holdState
    hold(ax, 'off');
  end
  if nargout == 1
    varargout{1} = h;
  end
end
%=============================================================================
function [theta, rho, lineArguments] = polarArguments(args)
  if isempty(args) || ~isnumeric(args{1})
    error('Nelson:polar:nonNumericInput', 'Theta and rho must be numeric.');
  end
  if numel(args) >= 2 && isnumeric(args{2})
    theta = double(args{1});
    rho = double(args{2});
    lineArguments = args(3:end);
  else
    rho = double(args{1});
    theta = reshape(1:numel(rho), size(rho));
    lineArguments = args(2:end);
  end
  if ~isequal(size(theta), size(rho))
    error('Nelson:polar:sizeMismatch', 'Theta and rho must have the same size.');
  end
end
%=============================================================================
