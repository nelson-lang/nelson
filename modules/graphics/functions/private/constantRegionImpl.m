%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function h = constantRegionImpl(interceptAxis, args)
  % shared implementation of xregion (InterceptAxis 'x') and yregion ('y')
  args = convertStringToCharArgs(args);
  [parent, args] = graphicsParseParent(args);
  [values, args] = regionValues(args);
  if rem(numel(args), 2) ~= 0
    error('Nelson:graphics:invalidNameValueArguments', 'Invalid parameter/value pair arguments.');
  end
  count = size(values, 2);
  h = gobjects(count, 1);
  for k = 1:count
    callArgs = [{'InterceptAxis', interceptAxis, 'Value', values(:, k)'}, args];
    if ~isempty(parent)
      callArgs = [{'Parent', parent}, callArgs];
    end
    h(k) = nelson.graphics.internal.constantRegion(callArgs{:});
  end
end
%=============================================================================
function [values, args] = regionValues(args)
  % one band per column of a 2-row matrix, or per pair of the two vectors
  if isempty(args) || ~isRegionValue(args{1})
    error('Nelson:graphics:regionTooFewInputs', 'Minimum and maximum values expected.');
  end
  first = double(args{1});
  if numel(args) >= 2 && isRegionValue(args{2})
    second = double(args{2});
    if numel(first) ~= numel(second)
      error('Nelson:graphics:regionUnevenVectors', 'Vectors must have the same length.');
    end
    values = [first(:)'; second(:)'];
    args = args(3:end);
    return
  end
  if isvector(first) && numel(first) == 2
    values = first(:);
  elseif size(first, 1) == 2
    values = first;
  else
    error('Nelson:graphics:regionTooFewInputs', 'Minimum and maximum values expected.');
  end
  args = args(2:end);
end
%=============================================================================
function tf = isRegionValue(value)
  tf = (isnumeric(value) || islogical(value)) && isreal(value) && ~isempty(value);
end
%=============================================================================
