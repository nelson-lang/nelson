%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ENGLISH IMPOSED-->
%=============================================================================
% Unit Conversion block: y is u expressed in OutputUnit when u is in InputUnit.
%=============================================================================
function p = uc_write(doc)
  p = [tempname(), '.nflow'];
  fid = fopen(p, 'w');
  fwrite(fid, jsonencode(doc));
  fclose(fid);
end
%=============================================================================
function y = uc_run(value, inUnit, outUnit)
  c = struct('id', 'c', 'type', 'Constant', 'inputs', 0, 'outputs', 1, 'params', struct('Value', value));
  u = struct('id', 'u', 'type', 'UnitConversion', 'inputs', 1, 'outputs', 1, ...
    'params', struct('InputUnit', inUnit, 'OutputUnit', outUnit));
  tw = struct('id', 'tw', 'type', 'ToWorkspace', 'inputs', 1, 'outputs', 0, 'params', struct('VariableName', 'y'));
  conns = {struct('from', 'c', 'to', 'u', 'fromIndex', 0, 'toIndex', 0), ...
    struct('from', 'u', 'to', 'tw', 'fromIndex', 0, 'toIndex', 0)};
  doc = struct('blocks', {{c, u, tw}}, 'connections', {conns}, 'runtime', 0.1, 'sampleTime', 0.05);
  out = sim(uc_write(doc));
  y = out.logsout(1).values(end, :);
end
%=============================================================================
assert_istrue(abs(uc_run(36, 'km/h', 'm/s') - 10) < 1e-12);
assert_istrue(abs(uc_run(100, 'degC', 'degF') - 212) < 1e-9);
assert_istrue(abs(uc_run(0, 'degC', 'K') - 273.15) < 1e-12);
assert_istrue(abs(uc_run(60, 'rpm', 'rad/s') - 2 * pi) < 1e-12);
assert_istrue(abs(uc_run(1, 'kW.h', 'J') - 3.6e6) < 1e-6);
assert_istrue(abs(uc_run(2, 'N*m', 'kg.m2/s2') - 2) < 1e-12);
assert_istrue(abs(uc_run(1, 'bar', 'kPa') - 100) < 1e-9);
assert_istrue(abs(uc_run(5, 'mm', 'm') - 0.005) < 1e-15);
y = uc_run([1, 2, 3], 'm', 'cm');
assert_istrue(max(abs(y - [100, 200, 300])) < 1e-9);
% A temperature difference has no offset: degC per second to K per second.
assert_istrue(abs(uc_run(3, 'degC/s', 'K/s') - 3) < 1e-12);
%=============================================================================
% Incompatible or unknown units stop the simulation.
id = '';
try
  uc_run(1, 'm', 's');
catch e
  id = e.message;
end
assert_istrue(contains(id, 'not compatible'));
id = '';
try
  uc_run(1, 'm', 'furlong');
catch e
  id = e.message;
end
assert_istrue(contains(id, 'unknown unit'));
%=============================================================================
% The factors of the block, as used by the SSP import and export.
[g, b, ok, msg] = nelson.nflow.internal.unitConversion('degF', 'degC');
assert_istrue(ok);
assert_istrue(isempty(msg));
assert_istrue(abs(g - 5 / 9) < 1e-15);
assert_istrue(abs(b + 160 / 9) < 1e-12);
[~, ~, ok, msg] = nelson.nflow.internal.unitConversion('m', 'kg');
assert_isfalse(ok);
assert_istrue(contains(msg, 'not compatible'));
%=============================================================================
