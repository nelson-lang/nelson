%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = drss(varargin)
  % random stable discrete-time model
  % sys = drss(n)
  % sys = drss(n, p, m)
  % sys = drss(n, p, m, s1, s2, ...)
  nargoutchk(0, 1);
  sys = lti.randomModel(varargin, -1);
end
%=============================================================================
