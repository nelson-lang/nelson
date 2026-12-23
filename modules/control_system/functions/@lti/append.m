%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = append(varargin)
  % block diagonal arrangement of models
  sys = varargin{1};
  for k = 2:nargin
    sys = lti.joinModels(sys, varargin{k}, 'append');
  end
end
%=============================================================================
