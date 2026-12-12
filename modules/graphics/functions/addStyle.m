%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function addStyle(t, s, target, targetIndex)
  % addStyle(t, s) styles the whole table.
  % addStyle(t, s, target, targetIndex) styles cells, rows or columns.
  if nargin ~= 2 && nargin ~= 4
    error('Nelson:addStyle:wrongNumberOfInputs', 'Wrong number of input arguments: 2 or 4 expected.');
  end
  nargoutchk(0, 0);
  if ~(isscalar(t) && isgraphics(t, 'uitable'))
    error('Nelson:addStyle:uitableExpected', 'A uitable handle is expected.');
  end
  if ~(isa(s, 'uistyle') && isscalar(s))
    error('Nelson:addStyle:uistyleExpected', 'A scalar uistyle object is expected.');
  end
  if nargin == 2
    target = 'table';
    targetIndex = '';
  else
    [target, targetIndex] = checkStyleTarget(target, targetIndex);
  end
  [targets, indices, styles] = uitableStyleEntries(t);
  targets{end + 1, 1} = target;
  indices{end + 1, 1} = targetIndex;
  if isempty(styles)
    styles = s;
  else
    styles(end + 1, 1) = s;
  end
  nelson.graphics.internal.uitableStyleConfigurations(t, uitableStyleTable(targets, indices, styles));
end
%=============================================================================
function [target, targetIndex] = checkStyleTarget(target, targetIndex)
  if isStringScalar(target)
    target = char(target);
  end
  choices = {'cell', 'row', 'column', 'table'};
  match = [];
  if ischar(target) && isrow(target)
    match = find(strcmpi(choices, target));
  end
  if isempty(match)
    error('Nelson:addStyle:invalidTarget', 'Target must be ''cell'', ''row'', ''column'' or ''table''.');
  end
  target = choices{match};
  switch target
    case 'cell'
      if ~(isPositiveIntegers(targetIndex) && ismatrix(targetIndex) && size(targetIndex, 2) == 2 && ~isempty(targetIndex))
        error('Nelson:addStyle:invalidCellIndex', 'Cell target index must be an N-by-2 matrix of positive integers.');
      end
      targetIndex = double(targetIndex);
    case 'row'
      if ~(isPositiveIntegers(targetIndex) && isvector(targetIndex))
        error('Nelson:addStyle:invalidRowIndex', 'Row target index must be a positive integer or a vector of positive integers.');
      end
      targetIndex = double(targetIndex(:).');
    case 'column'
      if isPositiveIntegers(targetIndex) && isvector(targetIndex)
        targetIndex = double(targetIndex(:).');
      elseif isStringScalar(targetIndex)
        targetIndex = char(targetIndex);
      elseif ~((ischar(targetIndex) && isrow(targetIndex)) || (isstring(targetIndex) && isvector(targetIndex)) || (iscellstr(targetIndex) && ~isempty(targetIndex)))
        error('Nelson:addStyle:invalidColumnIndex', 'Column target index must be positive integers, a text, a string array or a cell array of texts.');
      end
    case 'table'
      if ~(ischar(targetIndex) && isempty(targetIndex))
        error('Nelson:addStyle:invalidTableIndex', 'Table target index must be ''''.');
      end
      targetIndex = '';
  end
end
%=============================================================================
function tf = isPositiveIntegers(value)
  tf = isnumeric(value) && isreal(value) && ~isempty(value) && all(isfinite(value(:))) && ...
  all(value(:) >= 1) && all(value(:) == fix(value(:)));
end
%=============================================================================
