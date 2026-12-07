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
% NFlow.ssp.writeSsv writes parameter values as a .ssv file and
% NFlow.ssp.readSsv reads them back, by type.
%=============================================================================
d = tempname();
mkdir(d);
f = fullfile(d, 'p.ssv');
pv = struct('k', 2.5, 'enabled', true, 'off', false, 'n', int32(-3));
NFlow.ssp.writeSsv(f, pv, 'set1');
text = fileread(f);
assert_istrue(contains(text, '<ssv:ParameterSet version="1.0" name="set1"'));
assert_istrue(contains(text, '<ssv:Parameter name="k"><ssv:Real value="2.5"/></ssv:Parameter>'));
assert_istrue(contains(text, '<ssv:Parameter name="enabled"><ssv:Boolean value="true"/></ssv:Parameter>'));
assert_istrue(contains(text, '<ssv:Parameter name="n"><ssv:Integer value="-3"/></ssv:Parameter>'));
[valid, report] = NFlow.ssp.validate(f);
assert_istrue(valid);
assert_isequal(numel(report), 0);
back = NFlow.ssp.readSsv(f);
assert_isequal(back.k, 2.5);
assert_isequal(back.enabled, true);
assert_isequal(back.off, false);
assert_isequal(back.n, -3);
assert_isequal(class(back.n), 'double');
%=============================================================================
% Default set name; other value types are kept as written; names are made
% valid field names.
g = fullfile(d, 'q.ssv');
NFlow.ssp.writeSsv(g, struct('x', 1));
assert_istrue(contains(fileread(g), 'name="parameters"'));
h = fullfile(d, 'r.ssv');
ssv = ['<?xml version="1.0" encoding="UTF-8"?>', newline, ...
  '<ssv:ParameterSet version="2.0" name="r" ', ...
  'xmlns:ssv="http://ssp-standard.org/SSP1/SystemStructureParameterValues">', ...
  '<ssv:Parameters>', ...
  '<ssv:Parameter name="Motor.R"><ssv:Float64 value="0.5"/></ssv:Parameter>', ...
  '<ssv:Parameter name="label"><ssv:String value="drive"/></ssv:Parameter>', ...
  '<ssv:Parameter name="count"><ssv:UInt8 value="7"/></ssv:Parameter>', ...
  '</ssv:Parameters></ssv:ParameterSet>', newline];
fid = fopen(h, 'wt');
fwrite(fid, ssv);
fclose(fid);
back = NFlow.ssp.readSsv(h);
assert_isequal(back.Motor_R, 0.5);
assert_isequal(back.label, 'drive');
assert_isequal(back.count, 7);
%=============================================================================
% Errors.
assert_checkerror('NFlow.ssp.readSsv(fullfile(d, ''none.ssv''))', ['File not found: ', fullfile(d, 'none.ssv')]);
k = fullfile(d, 'not_a_set.ssv');
fid = fopen(k, 'wt');
fwrite(fid, '<?xml version="1.0"?><root/>');
fclose(fid);
assert_checkerror('NFlow.ssp.readSsv(k)', ['Not an SSP parameter set (expected ssv:ParameterSet): ', k]);
assert_checkerror('NFlow.ssp.writeSsv(fullfile(d, ''x.ssv''), 3)', 'A scalar structure of parameter values expected.');
rmdir(d, 's');
%=============================================================================
