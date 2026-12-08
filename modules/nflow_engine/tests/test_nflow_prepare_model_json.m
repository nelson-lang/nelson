%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
doc = struct();
doc.blocks = {...
  struct('id', 'V1', 'type', 'ConstantVoltage', 'params', struct('V', 1)), ...
  struct('id', 'R1', 'type', 'Resistor', 'params', struct('R', 1)), ...
  struct('id', 'G', 'type', 'Ground', 'params', struct())};
doc.physicalWires = {...
  struct('pins', {{'V1.p', 'R1.p'}}), ...
  struct('pins', {{'R1.n', 'V1.n', 'G.p'}})};
doc.connections = {};
doc.solver = 'dae';
doc.runtime = 1;
doc.sampleTime = 0.1;

prepared = NFlow.internal.prepareModelJson(jsonencode(doc));
assert_istrue(isempty(strfind(prepared, 'physicalWires')));
assert_istrue(~isempty(strfind(prepared, 'physicalIsland')));

% An nflow-3 causal model is left as it is.
causal = '{"format":"nflow-3","blocks":[],"connections":[],"solver":"ode4","runtime":1,"sampleTime":0.1}';
assert_istrue(strcmp(NFlow.internal.prepareModelJson(causal), causal));
% A model without format is an nflow-3 model, left as it is.
noFormat = '{"blocks":[{"id":"g","type":"Gain","params":{"Gain":2}}],"connections":[],"solver":"ode4","runtime":1,"sampleTime":0.1}';
assert_istrue(strcmp(NFlow.internal.prepareModelJson(noFormat), noFormat));
% An nflow-2 model is no longer read.
legacy = '{"format":"nflow-2","blocks":[{"id":"g","type":"gain","params":{"Gain":2}}],"connections":[],"solver":"ode4","runtime":1,"sampleTime":0.1}';
id = '';
msg = '';
try
  NFlow.internal.prepareModelJson(legacy);
catch e
  id = e.identifier;
  msg = e.message;
end
assert_isequal(id, 'Nelson:nflow_engine:unsupportedFormatVersion');
assert_isequal(msg, 'Format ''nflow-2'' is no longer read: NFlow reads nflow-3 files.');
% A format of a later version is refused too.
id = '';
try
  NFlow.internal.prepareModelJson('{"format":"nflow-4","blocks":[],"connections":[]}');
catch e
  id = e.identifier;
end
assert_isequal(id, 'Nelson:nflow_engine:unsupportedFormatVersion:newer');
%=============================================================================
