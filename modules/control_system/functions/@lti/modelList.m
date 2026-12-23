%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function models = modelList(sys)
  % models of an array as a cell array, or the model itself
  if isa(sys, 'lti') && ~isempty(sys.ModelsValue)
    models = sys.ModelsValue;
  else
    models = {sys};
  end
end
%=============================================================================
