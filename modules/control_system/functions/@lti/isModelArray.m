%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = isModelArray(varargin)
  % true when one of the arguments is an array of models
  res = false;
  for k = 1:nargin
    if isa(varargin{k}, 'lti') && ~isempty(varargin{k}.ModelsValue)
      res = true;
      return
    end
  end
end
%=============================================================================
