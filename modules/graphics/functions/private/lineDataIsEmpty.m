%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tf = lineDataIsEmpty(values)
  % True when every coordinate array of one series is empty: the series draws no line.
  % Data holding an empty array is checked first: types, then an empty array next to a
  % nonempty one is a size error. Data without any empty array returns at once.
  tf = false;
  if ~hasEmptyValue(values)
    return
  end
  nbEmpty = 0;
  for k = 1:numel(values)
    value = values{k};
    if ~(isnumeric(value) || islogical(value) || isa(value, 'datetime') || isa(value, 'duration') ...
        || iscategorical(value))
      error('Nelson:graphics:invalidInputArguments', 'Invalid input arguments.');
    end
    if numel(size(value)) > 2
      error('Nelson:expected2D', '%s must be 2-D.', 'Data');
    end
    nbEmpty = nbEmpty + isempty(value);
  end
  tf = (nbEmpty == numel(values));
  if ~tf && (nbEmpty > 0)
    error('Nelson:dimagree:dimensionsDoNotMatch', 'Dimensions do not match.');
  end
end
%=============================================================================
