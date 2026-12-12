%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function pv = readSsv(ssvFile)
  % Parameter values of a parameter set file (.ssv).
  %   pv = NFlow.ssp.readSsv(ssvFile)
  %
  %   Returns a structure with one field per parameter: numeric values as
  %   double, Boolean values as logical, the other values (String,
  %   Enumeration, Binary) as written. Parameter names are made valid field
  %   names (characters other than letters, digits and _ become _).
  narginchk(1, 1);
  ssvFile = convertStringsToChars(ssvFile);
  if ~ischar(ssvFile) || ~isfile(ssvFile)
    error('Nelson:nflow_ssp:fileNotFound', 'File not found: %s', char(ssvFile));
  end
  tree = nelson.nflow.internal.sspXmlread(ssvFile);
  if ~strcmp(ssp_local(tree), 'ParameterSet') || ~strcmp(tree.ns, ssp_ns('ssv'))
    error('Nelson:nflow_ssp:notParameterSet', ...
      'Not an SSP parameter set (expected ssv:ParameterSet): %s', ssvFile);
  end
  pv = ssp_parameter_values(ssp_parse_ssv(tree), struct());
end
%=============================================================================
