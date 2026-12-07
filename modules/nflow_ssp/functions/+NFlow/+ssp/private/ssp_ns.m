%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function ns = ssp_ns(kind)
  % Namespace URI of an SSP file family ('ssd', 'ssc', 'ssv', 'ssm', 'ssb').
  % SSP 1.0 and 2.0 share the same URIs; only the version attribute differs.
  base = 'http://ssp-standard.org/SSP1/';
  switch kind
    case 'ssd'
      ns = [base, 'SystemStructureDescription'];
    case 'ssc'
      ns = [base, 'SystemStructureCommon'];
    case 'ssv'
      ns = [base, 'SystemStructureParameterValues'];
    case 'ssm'
      ns = [base, 'SystemStructureParameterMapping'];
    case 'ssb'
      ns = [base, 'SystemStructureSignalDictionary'];
    otherwise
      error('Nelson:nflow_ssp:internal', 'Unknown SSP namespace kind: %s', kind);
  end
end
%=============================================================================
