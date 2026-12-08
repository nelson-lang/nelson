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
%   d = nflow_blocks_block_diagram(blocks, connections, outBlock, nOut, varPrefix)
%
% A diagram made of `blocks` and `connections` (cells of structs) where each
% output port k (1..nOut) of the block `outBlock` goes both to a root Outport
% 'y<k>' and to a ToWorkspace block writing the variable <varPrefix><k>, as
% nflow_codegen_check_numeric expects. Discrete solver, base step 0.1 s,
% duration 1 s (the caller may override these fields).
%=============================================================================
function d = nflow_blocks_block_diagram(blocks, connections, outBlock, nOut, varPrefix)
  for k = 1:nOut
    yid = sprintf('y%d', k);
    wid = sprintf('w%d', k);
    blocks{end + 1} = struct('id', yid, 'type', 'Outport', 'inputs', 1, 'outputs', 0, ...
        'params', struct('Port', k));
    blocks{end + 1} = struct('id', wid, 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, ...
        'params', struct('VariableName', sprintf('%s%d', varPrefix, k), 'SaveFormat', 'Array', ...
        'Decimation', 1, 'MaxDataPoints', 'inf'));
    connections{end + 1} = struct('from', outBlock, 'to', yid, 'fromIndex', k - 1, 'toIndex', 0);
    connections{end + 1} = struct('from', outBlock, 'to', wid, 'fromIndex', k - 1, 'toIndex', 0);
  end
  d = struct();
  d.blocks = blocks;
  d.connections = connections;
  d.sampleTime = 0.1;
  d.duration = 1.0;
  d.solver = 'discrete';
  d.variables = struct();
end
%=============================================================================
