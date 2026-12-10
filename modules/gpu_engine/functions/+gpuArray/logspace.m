%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function r = logspace(a, b, varargin)
  r = gpuArray(single(10 .^ builtin('linspace', double(a), double(b), varargin{:})));
end
%=============================================================================
