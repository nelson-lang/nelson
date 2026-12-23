%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function A = assignChained(A, S, B)
  % apply all the indexing steps in one assignment
  target = 'A';
  for k = 1:numel(S)
    switch S(k).type
      case '()'
        if k < numel(S) && ~strcmp(S(k + 1).type, '.')
          error('Nelson:operators:invalidSubsType', '%s expected.', ...
            'Field name after ''()'' indexing');
        end
        step = '(S(%d).subs{:})';
      case '{}'
        step = '{S(%d).subs{:}}';
      case '.'
        step = '.(S(%d).subs)';
      otherwise
        error('Nelson:operators:invalidSubsType', '%s expected.', ...
          'Illegal indexing structure argument: type ''.'', ''{}'' or ''()''');
    end
    target = [target, sprintf(step, k)];
  end
  value = 'B';
  if strcmp(S(end).type, '()') && isequal(size(B), [0 0])
    % an empty value deletes only when it is written in the statement
    if ischar(B)
      value = '''''';
    elseif isa(B, 'double') && ~issparse(B)
      value = '[]';
    end
  end
  eval([target, ' = ', value, ';']);
end
%=============================================================================
