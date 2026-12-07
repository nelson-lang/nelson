%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function kids = ssp_kids(node, localName, nsKind)
  % Child elements of node whose local name is localName (all elements when
  % localName is empty). With nsKind ('ssd', 'ssc', ...), only children in
  % that SSP namespace are kept; nsKind may also be a full namespace URI.
  kids = {};
  if isempty(node) || ~isfield(node, 'children')
    return
  end
  wantNs = '';
  if nargin > 2 && ~isempty(nsKind)
    if any(nsKind == ':')
      wantNs = nsKind;
    else
      wantNs = ssp_ns(nsKind);
    end
  end
  for k = 1:numel(node.children)
    c = node.children{k};
    if c.tag(1) == '#'
      continue
    end
    if ~isempty(localName) && ~strcmp(ssp_local(c), localName)
      continue
    end
    if ~isempty(wantNs) && ~strcmp(c.ns, wantNs)
      continue
    end
    kids{end + 1} = c; %#ok<AGROW>
  end
end
%=============================================================================
