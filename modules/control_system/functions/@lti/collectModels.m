%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = collectModels(sys, fcn)
  % one scalar result for each model, in an array with the size of the model array
  models = lti.modelList(sys);
  for k = 1:numel(models)
    value = fcn(models{k});
    if k == 1
      res = repmat(value, size(models));
    else
      res(k) = value;
    end
  end
end
%=============================================================================
