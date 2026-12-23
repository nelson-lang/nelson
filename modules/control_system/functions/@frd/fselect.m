%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = fselect(sys, varargin)
  % sys = fselect(sys, index) keeps the frequencies with these positions
  % sys = fselect(sys, fmin, fmax) keeps an interval of frequencies
  narginchk(2, 3);
  nargoutchk(0, 1);
  index = varargin{1};
  if nargin == 3
    index = sys.Frequency >= varargin{1} & sys.Frequency <= varargin{2};
  end
  sys = selectPoints(sys, index);
end
%=============================================================================
