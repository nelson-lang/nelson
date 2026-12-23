%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function a = subsasgn(a, s, b)
  if numel(s) > 1 || ~strcmp(s(1).type, '()')
    error('Nelson:gpuArray:invalidIndexedAssignment', 'gpuArray: only () indexed assignment is supported.');
  end
  if ~isgpuarray(a)
    % a host array receiving device values becomes a device array
    a = gpuArray(a);
  end
  isEmptyValue = isnumeric(b) && ~isgpuarray(b) && isequal(size(b), [0 0]);
  isDeletion = isEmptyValue && isa(b, 'double') && ~nelson.interpreter.internal.isComputedEmpty(b);
  if issparse(a) || issparse(b)
    % the assignment changes the pattern: done on the host, the result goes back to the device
    a = gpuArray(assignOnHost(gather(a), s(1).subs, gather(b), isDeletion));
    return
  end
  subs = s(1).subs;
  original = subs;
  n = numel(subs);
  % A(mask) = scalar: the device selects, nothing is read back
  if n == 1 && isgpuarray(subs{1}) && islogical(subs{1}) && isequal(size(subs{1}), size(a)) ...
      && isscalar(b) && isreal(b) && isreal(a) && ~ischar(b)
    cls = classUnderlying(a);
    if ~any(strcmp(cls, {'int32', 'uint32', 'int64', 'uint64'}))
      b = feval(cls, b);
      if ~isgpuarray(b)
        b = gpuArray(b);
      end
      a = __gpuArray_maskasgn__(a, subs{1}, b);
      return
    end
  end
  % deletion and growth change the shape: the host applies its rules, the result comes back
  reshaping = isEmptyValue;
  for k = 1:n
    if ischar(subs{k}) && isequal(subs{k}, ':')
      subs{k} = (1:__gpuArray_end__(a, k, n))';
    elseif islogical(subs{k})
      % a mask selects the positions of its true values
      subs{k} = find(subs{k});
    end
    if ~isempty(subs{k}) && gather(max(subs{k}(:))) > __gpuArray_end__(a, k, n)
      reshaping = true;
    end
  end
  if reshaping
    a = gpuArray(assignOnHost(gather(a), original, gather(b), isDeletion));
    return
  end
  a = __gpuArray_asgn__(a, b, subs{:});
end
%=============================================================================
function x = assignOnHost(x, subs, value, isDeletion)
  subs = cellfun(@gather, subs, 'UniformOutput', false);
  if isDeletion
    x(subs{:}) = [];
  else
    x(subs{:}) = value;
  end
end
%=============================================================================
