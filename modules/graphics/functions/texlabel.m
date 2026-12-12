%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function label = texlabel(expression, option)
  narginchk(1, 2);
  text = texlabelExpression(expression);
  literal = false;
  if nargin == 2
    literal = texlabelLiteral(option);
  end
  if isempty(text)
    label = '';
    return
  end
  label = strrep(strrep(strrep(text, '.^', '^'), '.*', '*'), './', '/');
  label = strrep(label, '*', ' ');
  label = braceExponents(label);
  label = wrapWords(label, literal);
  if literal
    label = strrep(label, '_', '\_');
  end
end
%=============================================================================
function text = texlabelExpression(expression)
  text = expression;
  if isstring(text) && isscalar(text) && ~ismissing(text)
    text = char(text);
  end
  if ~ischar(text) || ~(isrow(text) || isequal(size(text), [0 0]))
    error('Nelson:texlabel:invalidInput', 'Input must be a character vector or string scalar.');
  end
end
%=============================================================================
function literal = texlabelLiteral(option)
  literal = (ischar(option) || (isstring(option) && isscalar(option))) && strcmp(option, 'literal');
  if ~literal
    error('Nelson:texlabel:invalidOption', 'Second argument must be ''literal''.');
  end
end
%=============================================================================
function label = braceExponents(label)
  % an exponent in parentheses becomes a group, x^(n+1) gives x^{n+1};
  % a function call keeps its parentheses inside the group, x^f(t) gives x^{f(t)}
  carets = find(label == '^');
  for k = numel(carets):-1:1
    label = braceExponent(label, carets(k) + 1);
  end
end
%=============================================================================
function label = braceExponent(label, first)
  opening = first;
  while opening <= numel(label) && isNameChar(label(opening))
    opening = opening + 1;
  end
  if opening > numel(label) || label(opening) ~= '('
    return
  end
  depth = cumsum((label(opening:end) == '(') - (label(opening:end) == ')'));
  closing = find(depth == 0, 1) + opening - 1;
  if isempty(closing)
    error('Nelson:texlabel:unbalancedParentheses', 'Unbalanced parentheses in exponent.');
  end
  if opening == first
    label([opening, closing]) = '{}';
  else
    label = [label(1:first - 1), '{', label(first:closing), '}', label(closing + 1:end)];
  end
end
%=============================================================================
function tf = isNameChar(c)
  tf = isletter(c) || (c >= '0' && c <= '9') || c == '_';
end
%=============================================================================
function label = wrapWords(label, literal)
  % a word is a run of letters, digits and dots ending with a letter or a digit
  isWordChar = isletter(label) | (label >= '0' & label <= '9') | label == '.';
  edges = diff([false, isWordChar, false]);
  starts = find(edges == 1);
  stops = find(edges == -1) - 1;
  pieces = cell(1, 2 * numel(starts) + 1);
  previous = 0;
  for k = 1:numel(starts)
    stop = starts(k) - 1 + find(label(starts(k):stops(k)) ~= '.', 1, 'last');
    if isempty(stop)
      continue
    end
    pieces{2 * k - 1} = label(previous + 1:starts(k) - 1);
    word = label(starts(k):stop);
    if ~literal
      word = texWord(word);
    end
    pieces{2 * k} = ['{', word, '}'];
    previous = stop;
  end
  pieces{end} = label(previous + 1:end);
  label = [pieces{:}];
end
%=============================================================================
function word = texWord(word)
  % a greek name gets its symbol; digits after the leading letters become a subscript
  letters = find(~isletter(word), 1) - 1;
  if isempty(letters)
    letters = numel(word);
  end
  head = word(1:letters);
  rest = word(letters + 1:end);
  if any(strcmp(head, greekNames()))
    head = ['\', head];
  end
  if letters > 0 && ~isempty(rest) && rest(1) >= '0' && rest(1) <= '9'
    count = find(rest == '.', 1) - 1;
    if isempty(count)
      count = numel(rest);
    end
    rest = ['_{', rest(1:count), '}', rest(count + 1:end)];
  end
  word = [head, rest];
end
%=============================================================================
function names = greekNames()
  names = {'alpha', 'beta', 'gamma', 'delta', 'epsilon', 'zeta', 'eta', 'theta', ...
    'iota', 'kappa', 'lambda', 'mu', 'nu', 'xi', 'pi', 'rho', 'sigma', 'tau', ...
    'upsilon', 'phi', 'chi', 'psi', 'omega', 'Gamma', 'Delta', 'Theta', 'Lambda', ...
    'Xi', 'Pi', 'Sigma', 'Upsilon', 'Phi', 'Psi', 'Omega'};
end
%=============================================================================
