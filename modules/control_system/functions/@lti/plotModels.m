%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function plotModels(fcn, outputCount, args)
  % one figure for each model of an array
  if outputCount > 0
    error('Nelson:control_system:singleModel', 'A single model is expected with output arguments.');
  end
  models = lti.modelList(args{1});
  for k = 1:numel(models)
    fcn(models{k}, args{2:end});
  end
end
%=============================================================================
