%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function kind = ssp_component_kind(e)
  % Kind of a component: 'fmu', 'ssd', 'ssp', 'modelica', 'empty' (2.0
  % component without source) or 'unknown'.
  type = lower(e.type);
  source = lower(e.source);
  k = find(source == '#', 1);
  if ~isempty(k)
    source = source(1:k - 1);
  end
  if isempty(e.source) || strcmp(e.source, '.') || strcmp(e.source, './')
    kind = 'empty';
  elseif strncmp(type, 'text/x-modelica', 15)
    kind = 'modelica';
  elseif strcmp(type, 'application/x-ssp-definition') || ~isempty(regexp(source, '\.ssd$', 'once'))
    kind = 'ssd';
  elseif strcmp(type, 'application/x-ssp-package') || ~isempty(regexp(source, '\.ssp$', 'once'))
    kind = 'ssp';
  elseif strcmp(type, 'application/x-fmu-sharedlibrary') || ~isempty(regexp(source, '\.fmu$', 'once'))
    kind = 'fmu';
  else
    kind = 'unknown';
  end
end
%=============================================================================
