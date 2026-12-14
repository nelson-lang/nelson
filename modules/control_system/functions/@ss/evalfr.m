%=============================================================================
% Copyright (c) 2017 October Daniel Mårtensson (Swedish Embedded Control Systems Toolbox)
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = evalfr(varargin)
  narginchk(2, 2);
  nargoutchk(0, 1);

  sys = varargin{1};
  w = varargin{2};
  A = sys.A;
  B = sys.B;
  C = sys.C;
  D = sys.D;
  E = sys.E;
  if isempty(E)
    E = eye(size(A, 1));
  end
  % evaluate the descriptor response C (w E - A)^-1 B + D at the complex point w
  varargout{1} = C * ((w * E - A) \ B) + D;
end
