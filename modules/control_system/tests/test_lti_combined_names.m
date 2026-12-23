%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% names of combined models, for the three classes
constructors = {@(m) tf(m), @(m) zpk(m), @(m) ss(m)};
for k = 1:3
  a = constructors{k}(tf(1, [1 2]));
  b = constructors{k}(tf(1, [1 3]));
  a.InputName = 'u';
  a.OutputName = 'y';
  b.InputName = 'v';
  b.OutputName = 'y';
  a.UserData = 1;
  a.Name = 'left';
  s = [a, b];
  asserts.isequal(s.InputName, {'u'; 'v'});
  asserts.isequal(s.OutputName, {'y'});
  asserts.isequal(s.UserData, []);
  asserts.isequal(s.Name, '');
  s = [a; b];
  asserts.isequal(s.InputName, {''});
  asserts.isequal(s.OutputName, {'y'; 'y'});
  s = append(a, b);
  asserts.isequal(s.InputName, {'u'; 'v'});
  asserts.isequal(s.OutputName, {'y'; 'y'});
  s = a + b;
  asserts.isequal(s.InputName, {''});
  asserts.isequal(s.OutputName, {'y'});
  s = a * b;
  asserts.isequal(s.InputName, {'v'});
  asserts.isequal(s.OutputName, {'y'});
  s = inv(constructors{k}(tf([1 1], [1 2], 'InputName', 'u', 'OutputName', 'y')));
  asserts.isequal(s.InputName, {'y'});
  asserts.isequal(s.OutputName, {'u'});
  asserts.isequal((-a).UserData, 1);
end
% an unset name takes the other one
a = tf(1, [1 2]);
b = tf(1, [1 3], 'InputName', 'v');
asserts.isequal((a + b).InputName, {'v'});
%=============================================================================
% time units must agree, except with a gain
a = tf(1, [1 2], 'TimeUnit', 'minutes');
asserts.checkerror('a + b', _('Time units must agree.'));
asserts.isequal((a + 2).TimeUnit, 'minutes');
%=============================================================================
