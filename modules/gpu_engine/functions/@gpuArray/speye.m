%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function S = speye(varargin)
  % speye(..., 'like', p): the sparse identity on the device, like the gpuArray p (its values are drawn on the host)
  args = splitLike(varargin);
  S = gpuArray(speye(args{:}));
end
%=============================================================================
