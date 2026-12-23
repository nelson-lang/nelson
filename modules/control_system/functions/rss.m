%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = rss(varargin)
  % random stable continuous-time model
  % sys = rss(n)
  % sys = rss(n, p, m)
  % sys = rss(n, p, m, s1, s2, ...)
  nargoutchk(0, 1);
  sys = lti.randomModel(varargin, 0);
end
%=============================================================================
