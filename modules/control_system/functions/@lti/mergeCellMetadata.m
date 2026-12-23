%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = mergeCellMetadata(left, leftCount, right, rightCount, mode)
  % names or units of joined channels, {} when they are all empty
  switch mode
    case 'left'
      value = left;
    case 'right'
      value = right;
    case 'concat'
      value = {};
      if ~isempty(left) || ~isempty(right)
        value = [expandMetadata(left, leftCount); expandMetadata(right, rightCount)];
      end
    case 'match'
      value = matchMetadata(left, right);
    otherwise
      error('Nelson:control_system:invalidSyntax', 'Invalid syntax.');
  end
end
%=============================================================================
function value = matchMetadata(left, right)
  % an empty text takes the other one, different texts clear all of them
  if isempty(left)
    value = right;
    return
  end
  value = left;
  if isempty(right)
    return
  end
  isUnset = cellfun('isempty', left);
  value(isUnset) = right(isUnset);
  isKnown = ~isUnset & ~cellfun('isempty', right);
  if ~isequal(left(isKnown), right(isKnown))
    value = {};
  end
end
%=============================================================================
function value = expandMetadata(value, count)
  if isempty(value)
    value = repmat({''}, count, 1);
  end
end
%=============================================================================
