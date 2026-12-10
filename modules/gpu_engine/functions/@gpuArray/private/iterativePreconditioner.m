%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [P, PH] = iterativePreconditioner(M, transposeFlag)
  % M \ r and M' \ r for the iterative solvers: a diagonal matrix divides on the device, a
  % function handle is called as it is (with 'notransp' or 'transp' when transposeFlag is set),
  % another matrix is solved on the host
  if nargin < 2
    transposeFlag = false;
  end
  P = [];
  PH = [];
  if isempty(M)
    return
  end
  if isa(M, 'function_handle')
    if transposeFlag
      P = @(r) M(r, 'notransp');
      PH = @(r) M(r, 'transp');
    else
      P = M;
      PH = M;
    end
    return
  end
  if isgpuarray(M)
    M = gather(M);
  end
  if isdiag(M)
    d = gpuArray(full(diag(M)));
    P = @(r) r ./ d;
    dH = conj(d);
    PH = @(r) r ./ dH;
  else
    P = @(r) gpuArray(M \ double(gather(r)));
    MH = M';
    PH = @(r) gpuArray(MH \ double(gather(r)));
  end
end
%=============================================================================
