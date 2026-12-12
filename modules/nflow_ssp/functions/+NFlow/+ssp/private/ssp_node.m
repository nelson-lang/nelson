%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function node = ssp_node(tag, ns, attributes, children)
  % Build an XML element node for nelson.nflow.internal.sspXmlwrite.
  %   attributes is an N-by-2 cell {name, value}; empty values are skipped.
  if nargin < 3 || isempty(attributes)
    attributes = cell(0, 2);
  end
  if nargin < 4
    children = {};
  end
  keep = true(size(attributes, 1), 1);
  for k = 1:size(attributes, 1)
    v = attributes{k, 2};
    if isnumeric(v) || islogical(v)
      attributes{k, 2} = ssp_num2str(v);
    end
    keep(k) = ~isempty(attributes{k, 2});
  end
  attributes = attributes(keep, :);
  node = struct('tag', tag, 'ns', ns, 'attributes', {attributes}, ...
    'nsdecl', {cell(0, 2)}, 'children', {reshape(children, 1, [])}, 'text', '', 'line', 0);
end
%=============================================================================
