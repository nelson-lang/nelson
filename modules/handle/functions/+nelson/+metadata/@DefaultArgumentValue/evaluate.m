%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = evaluate(obj, varargin)
  references = obj.ReferencedArguments;
  if numel(varargin) ~= numel(references)
    error('Nelson:metadata:invalidArgumentCount', ...
      'One value is required for each referenced argument.');
  end
  expression = obj.Expression;
  names = cell(1, numel(references));
  for k = 1:numel(references)
    names{k} = references(k).Name;
  end
  evaluator = str2func(['@(' strjoin(names, ',') ') ' expression]);
  value = feval(evaluator, varargin{:});
end
%=============================================================================
