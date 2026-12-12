%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function out = rulerScale(dimension, nOut, args)
  % xscale, yscale and zscale: the scale of a ruler, read or set
  name = [lower(dimension), 'scale'];
  property = [dimension, 'Scale'];
  [ax, args] = rulerScaleTarget(convertStringToCharArgs(args));
  if isgraphics(ax, 'polaraxes')
    error('Nelson:rulerScale:polarAxes', '%s is not supported for polar axes.', name);
  end
  if ~isprop(ax, property)
    error('Nelson:rulerScale:invalidAxes', 'First argument must be an axes.');
  end
  out = {};
  if isempty(args)
    out = {get(ax, property)};
    return
  end
  if nOut > 0
    error('Nelson:nargoutchk:tooManyOutputs', 'Too many output arguments.');
  end
  value = args{1};
  if ~(ischar(value) && any(strcmpi(value, {'linear', 'log'})))
    error('Nelson:rulerScale:invalidScale', 'Scale must be ''linear'' or ''log''.');
  end
  set(ax, property, lower(value));
end
%=============================================================================
function [ax, args] = rulerScaleTarget(args)
  if isempty(args) || ischar(args{1})
    if numel(args) > 1
      error('Nelson:narginchk:tooManyInputs', 'Too many input arguments.');
    end
    ax = gca();
    return
  end
  ax = args{1};
  args = args(2:end);
  if ~(isscalar(ax) && isgraphics(ax))
    error('Nelson:rulerScale:invalidAxes', 'First argument must be an axes.');
  end
end
%=============================================================================
