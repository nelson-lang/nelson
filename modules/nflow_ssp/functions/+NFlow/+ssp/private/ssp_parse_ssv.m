%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function ps = ssp_parse_ssv(root)
  % Parameter set (ssv:ParameterSet element, inline or from a .ssv file).
  %   ps.name, ps.version, ps.parameters (struct array {name, description,
  %   type}), ps.enumerations, ps.units, ps.node
  ps = struct('name', ssp_attr(root, 'name'), 'version', ssp_attr(root, 'version'), ...
    'parameters', struct('name', {}, 'description', {}, 'type', {}, 'node', {}), ...
    'enumerations', ssp_parse_enums(root), 'units', ssp_parse_units(root), 'node', root);
  paramsNode = ssp_kid(root, 'Parameters', 'ssv');
  list = ssp_kids(paramsNode, 'Parameter', 'ssv');
  for k = 1:numel(list)
    p = list{k};
    ps.parameters(end + 1) = struct('name', ssp_attr(p, 'name'), ...
      'description', ssp_attr(p, 'description'), 'type', ssp_parse_type(p, 'ssv'), 'node', p); %#ok<AGROW>
  end
end
%=============================================================================
