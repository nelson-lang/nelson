%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = alim(varargin)
  narginchk(0, 2);
  args = convertStringToCharArgs(varargin);
  if ~isempty(args) && ~ischar(args{1}) && isscalar(args{1}) && isgraphics(args{1})
    ax = args{1};
    args(1) = [];
  else
    if isempty(args)
      ax = gca();
    else
      ax = [];
    end
  end
  if isempty(args)
    nargoutchk(0, 1);
    varargout{1} = ax.ALim;
    return
  end
  if numel(args) > 1
    error('Nelson:graphics:invalidInputArguments', 'Invalid input arguments.');
  end
  value = args{1};
  if ischar(value) && strcmpi(value, 'mode')
    nargoutchk(0, 1);
    if isempty(ax)
      ax = gca();
    end
    varargout{1} = ax.ALimMode;
    return
  end
  if nargout > 0
    error('Nelson:graphics:invalidOutputArgument', 'Invalid output argument.');
  end
  if ischar(value)
    if ~any(strcmpi(value, {'auto', 'manual'}))
      error('Nelson:alim:invalidMode', 'Mode must be ''auto'' or ''manual''.');
    end
    if isempty(ax)
      ax = gca();
    end
    ax.ALimMode = lower(value);
    return
  end
  if ~alimIsValidLimits(value)
    error('Nelson:alim:invalidLimits', ...
      'Limits must be a two-element numeric vector, increasing, with a finite lower bound.');
  end
  if isempty(ax)
    ax = gca();
  end
  ax.ALim = double(value(:)');
end
%=============================================================================
function tf = alimIsValidLimits(value)
  tf = isnumeric(value) && isreal(value) && numel(value) == 2 ...
    && isfinite(value(1)) && ~isnan(value(2)) && value(2) > value(1);
end
%=============================================================================
