%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function d = sspTreeDiff(a, b)
  % Internal: first structural difference between two XML files or trees,
  % '' when they are equivalent. Comments, namespace declarations,
  % prefixes and attribute order are ignored; text is compared trimmed.
  narginchk(2, 2);
  if ischar(a) || isstring(a)
    a = nelson.nflow.internal.sspXmlread(char(a));
  end
  if ischar(b) || isstring(b)
    b = nelson.nflow.internal.sspXmlread(char(b));
  end
  d = treeDiff(a, b, '');
end
%=============================================================================
function d = treeDiff(a, b, path)
  d = '';
  la = localName(a);
  lb = localName(b);
  if ~strcmp(la, lb) || ~strcmp(a.ns, b.ns)
    d = sprintf('%s: element %s vs %s', path, a.tag, b.tag);
    return
  end
  path = [path, '/', la];
  A = sortAttributes(a.attributes);
  B = sortAttributes(b.attributes);
  if ~isequal(A, B)
    d = sprintf('%s: attributes [%s] vs [%s]', path, formatAttributes(A), formatAttributes(B));
    return
  end
  ca = elementChildren(a);
  cb = elementChildren(b);
  if numel(ca) ~= numel(cb)
    d = sprintf('%s: %d vs %d children', path, numel(ca), numel(cb));
    return
  end
  if ~strcmp(strtrim(textOf(a)), strtrim(textOf(b)))
    d = sprintf('%s: text differs', path);
    return
  end
  for k = 1:numel(ca)
    d = treeDiff(ca{k}, cb{k}, path);
    if ~isempty(d)
      return
    end
  end
end
%=============================================================================
function l = localName(n)
  k = find(n.tag == ':', 1);
  if isempty(k)
    l = n.tag;
  else
    l = n.tag(k + 1:end);
  end
end
%=============================================================================
function A = sortAttributes(A)
  if isempty(A)
    A = cell(0, 2);
    return
  end
  A = A(~strncmp(A(:, 1), 'xmlns', 5), :);
  if ~isempty(A)
    A = sortrows(A);
  end
end
%=============================================================================
function s = formatAttributes(A)
  parts = cell(1, size(A, 1));
  for k = 1:size(A, 1)
    parts{k} = [A{k, 1}, '=', A{k, 2}];
  end
  s = strjoin(parts, ' ');
end
%=============================================================================
function c = elementChildren(n)
  c = {};
  for k = 1:numel(n.children)
    if n.children{k}.tag(1) ~= '#'
      c{end + 1} = n.children{k}; %#ok<AGROW>
    end
  end
end
%=============================================================================
function t = textOf(n)
  t = '';
  for k = 1:numel(n.children)
    if strcmp(n.children{k}.tag, '#text')
      t = [t, n.children{k}.text]; %#ok<AGROW>
    end
  end
end
%=============================================================================
