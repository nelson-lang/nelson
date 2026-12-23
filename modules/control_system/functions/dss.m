%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = dss(A, B, C, D, E, varargin)
  % sys = dss(A, B, C, D, E)
  % sys = dss(A, B, C, D, E, Ts)
  % sys = dss(..., name, value, ...)
  % sys = dss(A, B, C, D, E, model)
  narginchk(5, Inf);
  nargoutchk(0, 1);
  if nargin == 6 && islti(varargin{1})
    model = varargin{1};
    sys = lti.copyModelMetadata(ss(A, B, C, D, model.Ts), model);
  else
    sys = ss(A, B, C, D, varargin{:});
  end
  if ~isnumeric(E) || (~isempty(E) && ~isequal(size(E), size(sys.A)))
    error('Nelson:control_system:AAndESizeMismatch', 'Matrices A and E must have the same size.');
  end
  sys.E = double(E);
end
%=============================================================================
