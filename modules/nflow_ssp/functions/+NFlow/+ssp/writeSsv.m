%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function writeSsv(ssvFile, pv, setName)
  % Write a parameter name -> value structure as a parameter set file (.ssv).
  %   NFlow.ssp.writeSsv(ssvFile, pv)
  %   NFlow.ssp.writeSsv(ssvFile, pv, setName)
  %
  %   Each field of pv becomes a parameter: logical -> Boolean, integer ->
  %   Integer, any other value -> Real. The inverse of NFlow.ssp.readSsv.
  narginchk(2, 3);
  if nargin < 3 || isempty(setName)
    setName = 'parameters';
  end
  if ~isstruct(pv) || ~isscalar(pv)
    error('Nelson:nflow_ssp:invalidParameterValues', 'A scalar structure of parameter values expected.');
  end
  esc = @(s) strrep(strrep(strrep(strrep(char(s), '&', '&amp;'), '<', '&lt;'), '>', '&gt;'), '"', '&quot;');
  f = fieldnames(pv);
  body = '';
  for i = 1:numel(f)
    v = pv.(f{i});
    if islogical(v)
      if v
        val = 'true';
      else
        val = 'false';
      end
      typed = ['<ssv:Boolean value="', val, '"/>'];
    elseif isinteger(v)
      typed = ['<ssv:Integer value="', sprintf('%d', v), '"/>'];
    else
      typed = ['<ssv:Real value="', sprintf('%.15g', double(v)), '"/>'];
    end
    body = [body, '    <ssv:Parameter name="', esc(f{i}), '">', typed, '</ssv:Parameter>', newline]; %#ok<AGROW>
  end
  ssv = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
    '<ssv:ParameterSet version="1.0" name="', esc(setName), '"', ...
    ' xmlns:ssv="http://ssp-standard.org/SSP1/SystemStructureParameterValues"', ...
    ' xmlns:ssc="http://ssp-standard.org/SSP1/SystemStructureCommon">', newline, ...
    '  <ssv:Parameters>', newline, body, '  </ssv:Parameters>', newline, ...
    '</ssv:ParameterSet>', newline];
  fid = fopen(char(ssvFile), 'wt');
  if fid < 0
    error('Nelson:nflow_ssp:cannotWrite:ssv', 'Cannot write the file: %s', char(ssvFile));
  end
  fwrite(fid, ssv);
  fclose(fid);
end
%=============================================================================
