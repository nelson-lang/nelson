%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function r = linspace(a, b, varargin)
  % built in double precision on the host, stored in single precision on the device
  r = gpuArray(single(builtin('linspace', double(a), double(b), varargin{:})));
end
%=============================================================================
