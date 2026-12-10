%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function t = gputimeit(f, nOut)
  narginchk(1, 2);
  if ~isa(f, 'function_handle')
    error('Nelson:gputimeit:InvalidFunctionHandle', ...
      'First argument must be a function handle that takes no input argument.');
  end
  dev = gpuDevice();
  if nargin < 2
    % one output when the function returns one, none otherwise
    nOut = 1;
    try
      callWith(f, nOut);
    catch
      nOut = 0;
    end
  elseif ~isnumeric(nOut) || ~isscalar(nOut) || nOut < 0 || nOut ~= fix(nOut)
    error('Nelson:gputimeit:InvalidOutputCount', ...
      'Second argument must be a non-negative integer.');
  end
  % warm-up: compiles the kernels and fills the buffer pool
  callWith(f, nOut);
  raw = timeRuns(f, nOut, 1, dev);
  inner = max(ceil(0.001 / max(raw, eps)), 1);
  outer = 11;
  if outer * inner * raw > 15
    outer = max(ceil(15 / (inner * raw)), 3);
  end
  runs = zeros(1, outer);
  for k = 1:outer
    runs(k) = timeRuns(f, nOut, inner, dev);
  end
  runs = sort(runs);
  t = max(runs(ceil(outer / 2)) / inner, 0);
end
%=============================================================================
function out = callWith(f, nOut)
  % the results stay alive until the clock stops: an operation that waits for its
  % consumer is not dropped before it has run
  out = cell(1, nOut);
  if nOut == 0
    f();
  else
    [out{:}] = f();
  end
end
%=============================================================================
function elapsed = timeRuns(f, nOut, count, dev)
  % the clock stops once the device has finished, not once the work is queued
  kept = cell(1, count);
  wait(dev);
  tic;
  for k = 1:count
    kept{k} = callWith(f, nOut);
  end
  wait(dev);
  elapsed = toc;
  clear kept
end
%=============================================================================
