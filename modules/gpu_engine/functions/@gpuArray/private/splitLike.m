%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [args, prototype] = splitLike(args)
  % removes a trailing 'like', p pair from the arguments of a creator, gathers the others
  prototype = [];
  n = numel(args);
  if n >= 2 && (ischar(args{n - 1}) || isstring(args{n - 1})) && strcmpi(args{n - 1}, 'like')
    prototype = args{n};
    args = args(1:n - 2);
  end
  for k = 1:numel(args)
    if isgpuarray(args{k})
      args{k} = gather(args{k});
    end
  end
end
%=============================================================================
