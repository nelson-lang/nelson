%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = setDelayModel(varargin)
  % sys = setDelayModel(H, tau)
  % sys = setDelayModel(A, B1, B2, C1, C2, D11, D12, D21, D22, tau)
  if nargin ~= 2 && nargin ~= 10
    error('Nelson:control_system:wrongNumberOfArguments', 'Wrong number of input arguments.');
  end
  if nargin == 2
    model = varargin{1};
    if ~isa(model, 'ss')
      error('Nelson:control_system:invalidType', '%s expected.', 'State-space model');
    end
  else
    model = ss(varargin{1}, [varargin{2:3}], [varargin{4}; varargin{5}], ...
      [varargin{6:7}; varargin{8:9}]);
  end
  sys = connectDelays(model, varargin{end});
end
%=============================================================================
