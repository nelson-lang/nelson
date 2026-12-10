%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function varargout = pagefun(f, varargin)
  % the page functions and the element-wise functions run on all the pages at once on the device;
  % any other function handle runs page by page
  narginchk(2, Inf);
  if ischar(f) || isstring(f)
    f = str2func(char(f));
  end
  if ~isa(f, 'function_handle')
    error('Nelson:gpuArray:pagefunHandle', 'pagefun: a function handle expected.');
  end
  outputs = max(nargout, 1);
  name = func2str(f);
  if outputs == 1
    [done, value] = wholeArray(name, f, varargin);
    if done
      varargout{1} = value;
      return;
    end
  end
  pageDims = [];
  for k = 1:numel(varargin)
    s = size(varargin{k});
    s(end + 1:max(numel(s), numel(pageDims) + 2)) = 1;
    pd = s(3:end);
    pageDims(end + 1:numel(pd)) = 1;
    pd(end + 1:numel(pageDims)) = 1;
    if any(pageDims ~= pd & pageDims ~= 1 & pd ~= 1)
      error('Nelson:gpuArray:pagefunSize', 'pagefun: the page dimensions of the arguments must match or be 1.');
    end
    pageDims = max(pageDims, pd);
  end
  pages = prod(pageDims);
  results = cell(outputs, pages);
  for p = 1:pages
    subs = cell(1, numel(pageDims));
    [subs{:}] = ind2sub([pageDims 1], p);
    args = cell(1, numel(varargin));
    for k = 1:numel(varargin)
      a = varargin{k};
      s = size(a);
      s(end + 1:numel(pageDims) + 2) = 1;
      idx = cell(1, numel(pageDims));
      for d = 1:numel(pageDims)
        idx{d} = min(subs{d}, s(d + 2));
      end
      args{k} = a(:, :, idx{:});
    end
    [results{:, p}] = f(args{:});
  end
  for o = 1:outputs
    first = results{o, 1};
    stacked = cat(3, results{o, :});
    varargout{o} = reshape(stacked, [size(first, 1), size(first, 2), pageDims]);
  end
end
%=============================================================================
function [done, value] = wholeArray(name, f, args)
  done = true;
  value = [];
  switch name
    case {'mtimes', 'pagemtimes'}
      if numel(args) == 2
        value = pagemtimes(args{:});
        return;
      end
    case {'transpose', 'pagetranspose'}
      if numel(args) == 1
        value = pagetranspose(args{1});
        return;
      end
    case {'ctranspose', 'pagectranspose'}
      if numel(args) == 1
        value = pagectranspose(args{1});
        return;
      end
    case {'inv', 'pageinv'}
      if numel(args) == 1
        value = pageinv(args{1});
        return;
      end
    case {'mldivide', 'pagemldivide'}
      if numel(args) == 2
        value = pagemldivide(args{:});
        return;
      end
    case {'mrdivide', 'pagemrdivide'}
      if numel(args) == 2
        value = pagemrdivide(args{:});
        return;
      end
    case {'plus', 'minus', 'times', 'rdivide', 'ldivide', 'power', 'eq', 'ne', 'lt', 'le', 'gt', ...
        'ge', 'and', 'or', 'xor', 'atan2', 'hypot', 'max', 'min', 'mod', 'rem', 'abs', 'exp', ...
        'log', 'sqrt', 'sin', 'cos', 'tan', 'floor', 'ceil', 'round', 'fix', 'sign', 'real', ...
        'imag', 'conj', 'uminus', 'not', 'tanh', 'sinh', 'cosh'}
      if numel(args) >= 1 && numel(args) <= 2
        value = f(args{:});
        return;
      end
  end
  done = false;
end
%=============================================================================
