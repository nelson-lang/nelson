%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function name = graphicsFunctionDisplayName(functions, bracketed)
  % DisplayName of a function plot: the expression of its function in TeX, one item per
  % function of a parametric plot, in brackets for a line
  if nargin < 2
    bracketed = true;
  end
  if ~iscell(functions)
    functions = {functions};
  end
  names = cell(1, numel(functions));
  for k = 1:numel(functions)
    names{k} = functionTeX(functions{k});
  end
  name = strjoin(names, ',');
  if ~isscalar(names) && bracketed
    name = ['[', name, ']'];
  end
end
%=============================================================================
function tex = functionTeX(fn)
  if ~isa(fn, 'function_handle')
    tex = '';
    return
  end
  text = func2str(fn);
  if isempty(text) || text(1) ~= '@'
    tex = ['{', text, '}'];
    return
  end
  % the body follows the argument list
  closing = find(text == ')', 1);
  tex = expressionTeX(text(closing + 1:end));
end
%=============================================================================
function tex = expressionTeX(s)
  % names and numbers in braces, products as spaces, a parenthesized exponent in braces
  tex = '';
  k = 1;
  n = numel(s);
  while k <= n
    c = s(k);
    if isspace(c)
      k = k + 1;
    elseif isletter(c) || c == '_'
      last = k;
      while last < n && (isletter(s(last + 1)) || isDigit(s(last + 1)) || s(last + 1) == '_')
        last = last + 1;
      end
      word = s(k:last);
      if strcmp(word, 'pi')
        word = '\pi';
      end
      tex = [tex, '{', word, '}'];
      k = last + 1;
    elseif isDigit(c) || (c == '.' && k < n && isDigit(s(k + 1)))
      [number, k] = readNumber(s, k);
      tex = [tex, '{', number, '}'];
    elseif c == '.' && k < n && any(s(k + 1) == '*/\^')
      k = k + 1;
    elseif c == '*'
      tex = [tex, ' '];
      k = k + 1;
    elseif c == '^' && k < n && s(k + 1) == '('
      closing = matchingParenthesis(s, k + 1);
      tex = [tex, '^{', expressionTeX(s(k + 2:closing - 1)), '}'];
      k = closing + 1;
    else
      tex = [tex, c];
      k = k + 1;
    end
  end
end
%=============================================================================
function [number, k] = readNumber(s, k)
  first = k;
  n = numel(s);
  while k <= n && (isDigit(s(k)) || (s(k) == '.' && ~(k < n && any(s(k + 1) == '*/\^'))))
    k = k + 1;
  end
  if k < n && any(s(k) == 'eE') && (isDigit(s(k + 1)) || (any(s(k + 1) == '+-') && k + 1 < n && isDigit(s(k + 2))))
    k = k + 2;
    while k <= n && isDigit(s(k))
      k = k + 1;
    end
  end
  number = s(first:k - 1);
end
%=============================================================================
function closing = matchingParenthesis(s, opening)
  depth = 0;
  for closing = opening:numel(s)
    if s(closing) == '('
      depth = depth + 1;
    elseif s(closing) == ')'
      depth = depth - 1;
      if depth == 0
        return
      end
    end
  end
  closing = numel(s) + 1;
end
%=============================================================================
function tf = isDigit(c)
  tf = c >= '0' & c <= '9';
end
%=============================================================================
