%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
% A call used as a statement gets nargout 0, with or without a semicolon.
% Its first output, when the callee sets it, becomes ans; otherwise ans is unchanged.
%=============================================================================
global STMT_NARGOUT
WORK = [tempdir(), 'stmt_ans_', createGUID()];
mkdir(WORK);
mkdir([WORK, '/+stmtpkg']);
record = '  global STMT_NARGOUT; STMT_NARGOUT(end + 1) = nargout;';
files = {
  'stmtTwoOutputs.m', {'function [X, Y] = stmtTwoOutputs(varargin)', record, '  X = 1;', '  Y = 2;', 'end'};
  'stmtOptionalOutput.m', {'function X = stmtOptionalOutput()', record, '  if nargout > 0', '    X = 11;', ...
                          '  end', 'end'};
  'stmtUnsetOutput.m', {'function X = stmtUnsetOutput()', record, 'end'};
  'stmtSecondOnly.m', {'function [X, Y] = stmtSecondOnly()', '  Y = 52;', 'end'};
  'stmtNoOutput.m', {'function stmtNoOutput(varargin)', record, 'end'};
  'stmtVarargout.m', {'function varargout = stmtVarargout()', '  varargout = {21, 22};', 'end'};
  'stmtVarargoutByNargout.m', {'function varargout = stmtVarargoutByNargout()', ...
                               '  varargout = num2cell(1:nargout);', 'end'};
  'stmtMixedOutputs.m', {'function [X, varargout] = stmtMixedOutputs()', '  X = 41;', '  varargout = {42};', 'end'};
  '+stmtpkg/pf.m', {'function [X, Y] = pf()', record, '  X = 61;', '  Y = 62;', 'end'};
  'StmtProbe.m', {'classdef StmtProbe', '  methods', '    function [X, Y] = m(obj)', '      X = 71;', ...
                  '      Y = 72;', ...
                  '    end', '    function m0(obj)', '    end', '  end', '  methods (Static)', ...
                  '    function [X, Y] = s()', '      X = 81;', '      Y = 82;', '    end', '  end', 'end'};
  'stmtInFunction.m', {'function r = stmtInFunction()', '  stmtTwoOutputs();', '  r1 = ans;', '  abs(-2);', ...
                       '  r2 = ans;', '  stmtUnsetOutput();', '  r3 = ans;', '  r = [r1, r2, r3];', 'end'};
  'stmtInFunctionEval.m', {'function r = stmtInFunctionEval()', '  stmtTwoOutputs();', '  r = eval(''ans'');', 'end'};
  'stmtInFunctionHandle.m', {'function r = stmtInFunctionHandle()', '  h = @stmtTwoOutputs;', '  h();', ...
                             '  r = ans;', 'end'};
  'stmtExpressionInFunction.m', {'function r = stmtExpressionInFunction(x)', '  x + 1;', '  r = ans;', 'end'};
  'stmtShadowScript.m', {'numel = [7 8 9];'};
  'stmtShadowedCall.m', {'function r = stmtShadowedCall()', '  stmtShadowScript();', '  numel(1:3);', ...
                         '  r = ans;', 'end'};
  'stmtAssignedShadow.m', {'function r = stmtAssignedShadow()', '  if true', '    numel = [7 8 9];', ...
                           '  end', '  numel(2);', '  r = ans;', 'end'};
  'stmtLeafSet.m', {'function y = stmtLeafSet(x)', '  y = x + 1;', 'end'};
  'StmtValue.m', {'classdef StmtValue', '  properties', '    p = 0;', '  end', 'end'};
  'stmtFieldListInFunction.m', {'function r = stmtFieldListInFunction(s)', '  s(1:2).a;', ...
                                '  r1 = ans;', '  s.a;', '  r = [r1, ans];', 'end'};
  'stmtLeafUnset.m', {'function y = stmtLeafUnset(x)', '  z = x + 1;', 'end'};
  'stmtLeafNone.m', {'function stmtLeafNone(x)', '  z = x + 1;', 'end'};
  'stmtLeafCaller.m', {'function r = stmtLeafCaller()', '  r = zeros(1, 3);', '  for k = 1:3', ...
                       '    stmtLeafSet(k);', '    stmtLeafUnset(k);', '    stmtLeafNone(k);', ...
                       '    r(k) = ans;', '  end', 'end'};
};
for k = 1:size(files, 1)
  fid = fopen([WORK, '/', files{k, 1}], 'w');
  fprintf(fid, '%s\n', files{k, 2}{:});
  fclose(fid);
end
addpath(WORK);
%=============================================================================
% Displayed and quiet calls get nargout 0 and set ans to the first output.
STMT_NARGOUT = [];
clear ans
R = evalc('stmtTwoOutputs()');
asserts.isequal(numel(strfind(R, 'ans =')), 1);
asserts.isequal(ans, 1);
clear ans
stmtTwoOutputs();
asserts.isequal(ans, 1);
clear ans
R = evalc('stmtTwoOutputs');
asserts.istrue(contains(R, 'ans ='));
asserts.isequal(ans, 1);
clear ans
stmtTwoOutputs;
asserts.isequal(ans, 1);
clear ans
R = evalc('stmtTwoOutputs a b');
asserts.istrue(contains(R, 'ans ='));
asserts.isequal(ans, 1);
asserts.isequal(STMT_NARGOUT, zeros(1, 5));
%=============================================================================
% A first output left unset gives no ans and no error.
STMT_NARGOUT = [];
clear ans
R = evalc('stmtOptionalOutput()');
asserts.isequal(R, '');
asserts.isfalse(isvar('ans'));
stmtUnsetOutput();
stmtUnsetOutput
stmtSecondOnly();
stmtNoOutput();
stmtNoOutput
asserts.isfalse(isvar('ans'));
asserts.isequal(STMT_NARGOUT, zeros(1, 5));
ans = 99;
stmtOptionalOutput();
stmtUnsetOutput();
asserts.isequal(ans, 99);
%=============================================================================
% varargout
clear ans
stmtVarargout();
asserts.isequal(ans, 21);
clear ans
stmtVarargoutByNargout();
asserts.isfalse(isvar('ans'));
R = evalc('stmtMixedOutputs()');
asserts.istrue(contains(R, 'ans ='));
asserts.isequal(ans, 41);
%=============================================================================
% Function handles, called directly, through a cell or a field, or by feval.
STMT_NARGOUT = [];
h = @stmtTwoOutputs;
clear ans
R = evalc('h()');
asserts.istrue(contains(R, 'ans ='));
asserts.isequal(ans, 1);
clear ans
h();
asserts.isequal(ans, 1);
c = {h};
clear ans
c{1}();
asserts.isequal(ans, 1);
st.h = h;
clear ans
st.h();
asserts.isequal(ans, 1);
clear ans
R = evalc('feval(@stmtTwoOutputs)');
asserts.istrue(contains(R, 'ans ='));
asserts.isequal(ans, 1);
asserts.isequal(STMT_NARGOUT, zeros(1, 5));
STMT_NARGOUT = [];
h0 = @stmtNoOutput;
h0();
h0()
asserts.isequal(STMT_NARGOUT, [0 0]);
%=============================================================================
% Anonymous functions return the value of their body.
STMT_NARGOUT = [];
g = @() stmtTwoOutputs();
clear ans
R = evalc('g()');
asserts.istrue(contains(R, 'ans ='));
asserts.isequal(ans, 1);
asserts.isequal(STMT_NARGOUT, 0);
g0 = @() stmtNoOutput();
clear ans
g0();
g0()
asserts.isfalse(isvar('ans'));
g1 = @(x) x + 1;
g1(2);
asserts.isequal(ans, 3);
v = 5;
gv = @() v;
clear ans
gv();
asserts.isequal(ans, 5);
%=============================================================================
% Package functions, methods and static methods.
STMT_NARGOUT = [];
clear ans
stmtpkg.pf;
asserts.isequal(ans, 61);
clear ans
R = evalc('stmtpkg.pf()');
asserts.istrue(contains(R, 'ans ='));
asserts.isequal(ans, 61);
asserts.isequal(STMT_NARGOUT, [0 0]);
o = StmtProbe();
clear ans
o.m();
asserts.isequal(ans, 71);
clear ans
m(o);
asserts.isequal(ans, 71);
clear ans
o.m;
asserts.isequal(ans, 71);
clear ans
R = evalc('o.m()');
asserts.istrue(contains(R, 'ans ='));
asserts.isequal(ans, 71);
clear ans
o.m0;
o.m0();
o.m0()
asserts.isfalse(isvar('ans'));
StmtProbe.s;
asserts.isequal(ans, 81);
%=============================================================================
% eval and evalc
STMT_NARGOUT = [];
clear ans
eval('stmtTwoOutputs();'); %#ok<NLS0022>
asserts.isequal(ans, 1);
clear ans
R = evalc('stmtTwoOutputs()');
asserts.isequal(ans, 1);
x = eval('stmtTwoOutputs()'); %#ok<NLS0022>
asserts.isequal(x, 1);
asserts.isequal(STMT_NARGOUT, [0 0 1]);
%=============================================================================
% Builtins and expressions.
clear ans
R = evalc('disp(5)');
asserts.isfalse(isvar('ans'));
numel([1 2 3]);
asserts.isequal(ans, 3);
1 + 1;
asserts.isequal(ans, 2);
x = [10 20 30];
x(2);
asserts.isequal(ans, 20);
x;
asserts.isequal(ans, 20);
s.a = 5;
s.a;
asserts.isequal(ans, 5);
c = {7, 8};
c{2};
asserts.isequal(ans, 8);
clear ans
c{:};
asserts.isequal(ans, 8);
clear ans
R = evalc('c{:}');
asserts.isequal(numel(strfind(R, 'ans =')), 2);
asserts.isequal(ans, 8);
c = {};
clear ans
c{:};
asserts.isfalse(isvar('ans'));
%=============================================================================
% A field of a struct or object array is a comma-separated list too.
s = struct('a', {7, 8, 9});
s(1:2).a;
asserts.isequal(ans, 8);
s.a;
asserts.isequal(ans, 9);
s(1:2).('a');
asserts.isequal(ans, 8);
t.s = s;
t.s(1:2).a;
asserts.isequal(ans, 8);
t.s.a;
asserts.isequal(ans, 9);
q = {s};
q{1}(1:2).a;
asserts.isequal(ans, 8);
clear ans
R = evalc('s(1:2).a');
asserts.isequal(numel(strfind(R, 'ans =')), 2);
asserts.isequal(ans, 8);
R = evalc('t.s.a');
asserts.isequal(numel(strfind(R, 'ans =')), 3);
clear ans
eval('s(1:2).a;'); %#ok<NLS0022>
asserts.isequal(ans, 8);
clear ans
eval('t.s.a;'); %#ok<NLS0022>
asserts.isequal(ans, 9);
e = s([]);
clear ans
e.a;
asserts.isfalse(isvar('ans'));
R = evalc('e.a');
asserts.isequal(R, '');
asserts.isfalse(isvar('ans'));
asserts.isequal(stmtFieldListInFunction(s), [8 9]);
o = [StmtValue, StmtValue];
o(2).p = 4;
clear ans
o.p;
asserts.isequal(ans, 4);
R = evalc('o.p');
asserts.isequal(numel(strfind(R, 'ans =')), 2);
oe = o([]);
clear ans
oe.p;
asserts.isfalse(isvar('ans'));
%=============================================================================
% Inside functions.
asserts.isequal(stmtInFunction(), [1, 2, 2]);
asserts.isequal(stmtInFunctionEval(), 1);
asserts.isequal(stmtInFunctionHandle(), 1);
asserts.isequal(stmtExpressionInFunction(3), 4);
% a variable a script adds to a function does not hide a function it calls
asserts.isequal(stmtShadowedCall(), 3);
% a name the function body assigns stays a variable
asserts.isequal(stmtAssignedShadow(), 8);
% small callees without a scope: an unset output or no output leaves ans unchanged
asserts.isequal(stmtLeafCaller(), [2 3 4]);
%=============================================================================
rmpath(WORK);
clear o oe StmtProbe StmtValue
rmdir(WORK, 's');
clear global STMT_NARGOUT
%=============================================================================
