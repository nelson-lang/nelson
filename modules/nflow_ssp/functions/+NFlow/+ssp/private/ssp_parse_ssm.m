%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function map = ssp_parse_ssm(root)
  % Parameter mapping (ssm:ParameterMapping element, inline or from a .ssm).
  %   map.version, map.entries (struct array {source, target,
  %   suppressUnitConversion, transformation}), map.node
  map = struct('version', ssp_attr(root, 'version'), ...
    'entries', struct('source', {}, 'target', {}, 'suppressUnitConversion', {}, 'transformation', {}, 'node', {}), ...
    'node', root);
  list = ssp_kids(root, 'MappingEntry', 'ssm');
  for k = 1:numel(list)
    e = list{k};
    map.entries(end + 1) = struct('source', ssp_attr(e, 'source'), 'target', ssp_attr(e, 'target'), ...
      'suppressUnitConversion', strcmpi(ssp_attr(e, 'suppressUnitConversion', 'false'), 'true'), ...
      'transformation', ssp_parse_transformation(e), 'node', e); %#ok<AGROW>
  end
end
%=============================================================================
