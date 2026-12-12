%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function B = full(A)
  % a sparse gpuArray becomes dense on the device; a dense one is returned as it is
  B = nelson.gpu.internal.full(A);
end
%=============================================================================
