%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 2-->
% Causal parity fill (N8): the Math block applies an elementwise function
% selected by params.Function, one of the Math functions of the de facto
% standard (exp, log, 10^u, log10, magnitude^2, square, pow, conj, reciprocal,
% hypot, rem, mod). It is feedthrough. The trigonometric functions, sqrt and
% sign are other blocks (Trigonometry, Sqrt, Signum): Math refuses them and
% names the block to use.
%=============================================================================
function p = mf_write(json, stem)
  p = [tempname(), '.nflow'];
  fid = fopen(p, 'w'); fwrite(fid, json); fclose(fid);
end
%=============================================================================
function y = mf_eval(fn, value, fmt)
  % A dummy integrator gives the model a continuous state (the fixed-step
  % solver requires one); the Math path is independent and logged at t0.
  % A model without format is an nflow-3 model, read as it is.
  head = '{';
  if nargin > 2
    head = ['{"format":"', fmt, '",'];
  end
  m = [head, '"blocks":[', ...
    '{"id":"c","type":"Constant","inputs":0,"outputs":1,"params":{"Value":', ...
      sprintf('%.15g', value), '}},', ...
    '{"id":"f","type":"Math","inputs":1,"outputs":1,"params":{"Function":"', fn, '"}},', ...
    '{"id":"ig","type":"Integrator","inputs":1,"outputs":1,"params":{"InitialCondition":0}},', ...
    '{"id":"td","type":"ToWorkspace","inputs":1,"outputs":0,"params":{"VariableName":"d"}},', ...
    '{"id":"tw","type":"ToWorkspace","inputs":1,"outputs":0,"params":{"VariableName":"y"}}],', ...
    '"connections":[', ...
      '{"from":"c","to":"f","fromIndex":0,"toIndex":0},', ...
      '{"from":"f","to":"tw","fromIndex":0,"toIndex":0},', ...
      '{"from":"c","to":"ig","fromIndex":0,"toIndex":0},', ...
      '{"from":"ig","to":"td","fromIndex":0,"toIndex":0}],', ...
    '"solver":"ode1","runtime":0.1,"sampleTime":0.1}'];
  out = sim(mf_write(m, ['test_nflow_mf_', fn]));
  lg = out.logsout; nms = {lg.name};
  vals = lg(find(strcmp(nms, 'y'), 1)).values;
  y = vals(1);
end
%=============================================================================
function y = mf_eval2(fn, u1, u2)
  % Two-input functions (pow/hypot/rem/mod): u1 on port 0, u2 on port 1.
  m = ['{"blocks":[', ...
    '{"id":"c1","type":"Constant","inputs":0,"outputs":1,"params":{"Value":', sprintf('%.15g', u1), '}},', ...
    '{"id":"c2","type":"Constant","inputs":0,"outputs":1,"params":{"Value":', sprintf('%.15g', u2), '}},', ...
    '{"id":"f","type":"Math","inputs":2,"outputs":1,"params":{"Function":"', fn, '"}},', ...
    '{"id":"ig","type":"Integrator","inputs":1,"outputs":1,"params":{"InitialCondition":0}},', ...
    '{"id":"td","type":"ToWorkspace","inputs":1,"outputs":0,"params":{"VariableName":"d"}},', ...
    '{"id":"tw","type":"ToWorkspace","inputs":1,"outputs":0,"params":{"VariableName":"y"}}],', ...
    '"connections":[', ...
      '{"from":"c1","to":"f","fromIndex":0,"toIndex":0},', ...
      '{"from":"c2","to":"f","fromIndex":0,"toIndex":1},', ...
      '{"from":"f","to":"tw","fromIndex":0,"toIndex":0},', ...
      '{"from":"c1","to":"ig","fromIndex":0,"toIndex":0},', ...
      '{"from":"ig","to":"td","fromIndex":0,"toIndex":0}],', ...
    '"solver":"ode1","runtime":0.1,"sampleTime":0.1}'];
  out = sim(mf_write(m, ['test_nflow_mf2_', fn]));
  lg = out.logsout; nms = {lg.name};
  y = lg(find(strcmp(nms, 'y'), 1)).values(1);
end
%=============================================================================
assert_istrue(abs(mf_eval('exp', 0) - 1.0) < 1e-12);
assert_istrue(abs(mf_eval('log', exp(2)) - 2.0) < 1e-12);
assert_istrue(abs(mf_eval('log10', 1000) - 3.0) < 1e-12);
assert_istrue(abs(mf_eval('magnitude^2', -3) - 9.0) < 1e-12);
assert_istrue(abs(mf_eval('conj', -3) - (-3.0)) < 1e-12);
assert_istrue(abs(mf_eval('10^u', 2) - 100.0) < 1e-12);
assert_istrue(abs(mf_eval('square', -3) - 9.0) < 1e-12);
assert_istrue(abs(mf_eval('reciprocal', 4) - 0.25) < 1e-12);
assert_istrue(abs(mf_eval2('pow', 2, 3) - 8.0) < 1e-12);
assert_istrue(abs(mf_eval2('hypot', 3, 4) - 5.0) < 1e-12);
assert_istrue(abs(mf_eval2('rem', -7, 3) - (-1.0)) < 1e-12);
assert_istrue(abs(mf_eval2('mod', -7, 3) - 2.0) < 1e-12);
assert_istrue(abs(mf_eval2('mod', 7, -3) - (-2.0)) < 1e-12);
%=============================================================================
% The former NFlow extras are refused, naming the block of the standard to use.
extras = {'sin', 'Trigonometry'; 'cos', 'Trigonometry'; 'tan', 'Trigonometry'; ...
  'asin', 'Trigonometry'; 'acos', 'Trigonometry'; 'atan', 'Trigonometry'; ...
  'sinh', 'Trigonometry'; 'cosh', 'Trigonometry'; 'tanh', 'Trigonometry'; ...
  'sqrt', 'Sqrt'; 'sign', 'Signum'};
for k = 1:size(extras, 1)
  msg = '';
  try
    mf_eval(extras{k, 1}, 0.5, 'nflow-3');
  catch e
    msg = e.message;
  end
  assert_istrue(~isempty(strfind(msg, '(Math)')));
  assert_istrue(~isempty(strfind(msg, ['use a ', extras{k, 2}, ' block'])));
end
%=============================================================================
