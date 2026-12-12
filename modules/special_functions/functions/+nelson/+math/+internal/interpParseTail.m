%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [args, method, extrapMode, extrapValue] = interpParseTail(args, allowPchip)
  method = 'linear';
  extrapMode = 'default';
  extrapValue = NaN;

  if numel(args) >= 2
    tail = args{end};
    if isnumeric(tail) && isscalar(tail) && nelson.math.internal.interpIsText(args{end - 1})
      extrapMode = 'constant';
      extrapValue = tail;
      args(end) = [];
    end
  end

  if numel(args) >= 1 && nelson.math.internal.interpIsText(args{end})
    method = nelson.math.internal.interpMethod(args{end}, allowPchip, false);
    args(end) = [];
  end
end
%=============================================================================
