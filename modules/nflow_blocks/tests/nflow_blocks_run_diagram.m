%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Shared helper of the block tests (not a test itself: no test_ prefix).
%
%   [values, r] = nflow_blocks_run_diagram(d, names)
%
% Simulates the diagram d (struct) and returns, in the cell `values`, the
% base-workspace variables `names` written by its ToWorkspace blocks (each
% cleared afterwards). r is the decoded simulation result; on a failed run
% the values are empty.
%=============================================================================
function [values, r] = nflow_blocks_run_diagram(d, names)
  if ischar(names)
    names = {names};
  end
  r = jsondecode(nelson.nflow.internal.simulate(jsonencode(d)));
  values = cell(1, numel(names));
  for k = 1:numel(names)
    if evalin('base', ['exist(''', names{k}, ''', ''var'')'])
      values{k} = evalin('base', names{k});
      evalin('base', ['clear(''', names{k}, ''')']);
    end
  end
end
%=============================================================================
