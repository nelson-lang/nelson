%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
constructors = {@(m) tf(m), @(m) zpk(m), @(m) ss(m)};
for k = 1:3
  s = constructors{k}(tf({1 2}, {[1 2] [1 3]}));
  asserts.isequal(class(s.Notes), 'string');
  asserts.isequal(size(s.Notes), [0 1]);
  s.Notes = 'text';
  asserts.isequal(char(s.Notes), 'text');
  asserts.isequal(class(s.InputGroup), 'struct');
  asserts.istrue(isempty(fieldnames(s.InputGroup)));
  s.InputGroup.controls = [1 2];
  asserts.isequal(s.InputGroup.controls, [1 2]);
  asserts.isequal(size(s(1, 'controls')), [1 2]);
  s.Ts(1) = '';
  asserts.isequal(s.Ts, -1);
  s.Ts = 0;
  s.InputDelay = [1 2];
  asserts.isequal(s.InputDelay, [1; 2]);
  asserts.isequal(s(1, 2).InputDelay, 2);
  asserts.checkerror('s.InputDelay = -1;', _('Time delays must be finite and nonnegative numbers.'));
  set(s, 'InputName', 'u');
  asserts.isequal(s.InputName, {'u(1)'; 'u(2)'});
  asserts.isequal(get(s, 'InputName'), s.InputName);
  asserts.isequal(size(s(1, end)), [1 1]);
  asserts.isequal(s.outputn, {''});
end
%=============================================================================
% a channel delay is applied to the frequency response
w = 2;
expected = exp(-3i * w) / (1i * w + 2);
s = tf(1, [1 2], 'InputDelay', 1, 'OutputDelay', 2);
asserts.isapprox(freqresp(s, w), expected, 1e-12);
asserts.isapprox(evalfr(s, 1i * w), expected, 1e-12);
asserts.isapprox(evalfr(s * s, 1i * w), expected^2, 1e-12);
R = evalc('s');
asserts.istrue(contains(R, 'exp(-3*s) * '));
R = evalc('d = ss(s)');
asserts.istrue(contains(R, sprintf(_('Input delays (%s): %s'), 'seconds', '1')));
%=============================================================================
% factors normalized at low frequency
z = zpk(2, [-2 -4], 8);
z.DisplayFormat = 'frequency';
R = evalc('z');
asserts.istrue(contains(R, '-2 (1-s/2)'));
asserts.istrue(contains(R, '(1+s/2) (1+s/4)'));
z.DisplayFormat = 'time constant';
R = evalc('z');
asserts.istrue(contains(R, '(1+0.5s) (1+0.25s)'));
%=============================================================================
% the states added to a gain are not connected
s = ss([1 2]);
s.A = -1;
asserts.isequal(s.B, [0 0]);
asserts.isequal(s.C, 0);
%=============================================================================
