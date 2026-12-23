%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
e = [];
noncolon = _('Statement A(...) = [] can only contain one non-colon index.');
%=============================================================================
% tf: inputs and outputs, by number, logical and name
row = [tf(1, [1 1]), tf(2, [1 1]), tf(3, [1 1])];
row.InputName = {'a', 'b', 'c'};
row.InputUnit = {'V', 'A', 'W'};
row.OutputName = {'y'};
row.Name = 'nm';
row.UserData = 7;
indices = {2, [2 2], logical([0 1 0]), 'b', {'b'}};
for k = 1:numel(indices)
  R = row;
  R(:, indices{k}) = [];
  asserts.isequal(size(R), [1 2]);
  asserts.isequal(dcgain(R), [1 3]);
  asserts.isequal(reshape(R.InputName, 1, []), {'a', 'c'});
  asserts.isequal(reshape(R.InputUnit, 1, []), {'V', 'W'});
  asserts.isequal(R.OutputName, {'y'});
  asserts.isequal(R.Name, 'nm');
  asserts.isequal(R.UserData, 7);
end
%=============================================================================
R = row;
R(2) = [];
asserts.isequal(dcgain(R), [1 3]);
R = row;
R(:, []) = [];
asserts.isequal(size(R), [1 3]);
R = row;
R(1, :) = [];
asserts.isequal(size(R), [0 3]);
R = row;
R(:, :) = [];
asserts.isequal(size(R), [0 3]);
R = row;
R(:, 1:3) = [];
asserts.isequal(size(R), [1 0]);
column = [tf(1, [1 1]); tf(2, [1 1]); tf(3, [1 1])];
column(2) = [];
asserts.isequal(dcgain(column), [1; 3]);
%=============================================================================
R = row;
asserts.checkerror('R(:, 2) = e;', _('Matrix dimensions must agree.'));
asserts.checkerror('R(1, 2) = [];', noncolon);
asserts.checkerror('R(:, 5) = [];', _('Index is out of range for deletion.'));
asserts.checkerror('R(:, 0) = [];', _('Index is out of range for deletion.'));
asserts.checkerror('R(:, 1.5) = [];', _('Array indices must be positive integers or logical values.'));
asserts.checkerror('R(:, ''zz'') = [];', sprintf(_('The name "%s" does not match any channel.'), 'zz'));
asserts.checkerror('R(:) = [];', _('Use two or more subscripts to select or delete all elements, as in the "sys(:,:)" command.'));
M = [row; row];
asserts.checkerror('M(2) = [];', _('Use two or more subscripts to index into MIMO models, as in the "sys(2,1)" command.'));
asserts.isequal(size(R), [1 3]);
%=============================================================================
% ss: the states are kept
S = ss([-1 0; 0 -2], [1 2 3; 4 5 6], [1 2; 3 4], zeros(2, 3), 0.1);
S.InputName = {'a', 'b', 'c'};
R = S;
R(:, 2) = [];
asserts.isequal(R.A, S.A);
asserts.isequal(R.B, [1 3; 4 6]);
asserts.isequal(R.C, S.C);
asserts.isequal(R.D, zeros(2, 2));
asserts.isequal(R.Ts, 0.1);
asserts.isequal(reshape(R.InputName, 1, []), {'a', 'c'});
R = S;
R(1, :) = [];
asserts.isequal(R.B, S.B);
asserts.isequal(R.C, [3 4]);
asserts.isequal(size(R.D), [1 3]);
R = S;
asserts.istrue(assignmentFails(R, e));
%=============================================================================
% zpk: several inputs and outputs
Z = zpk({[], 1; 2, []}, {-1, -2; -3, -4}, [1 2; 3 4]);
asserts.isequal(size(Z), [2 2]);
asserts.isapprox(dcgain(Z), [1 -1; -2 1], 1e-12);
R = Z;
R(2, :) = [];
asserts.isequal(class(R), 'zpk');
asserts.isequal(R.K, [1 2]);
asserts.isequal(R.P, {-1, -2});
R = Z;
R(:, 1) = [];
asserts.isequal(R.K, [2; 4]);
R = Z;
R(:, 1:2) = [];
asserts.isequal(size(R), [2 0]);
R = [zpk([], -1, 1), zpk([], -2, 1), zpk([], -3, 1)];
asserts.isequal(class(R), 'zpk');
asserts.isequal(size(R), [1 3]);
R(2) = [];
asserts.isequal(R.P, {-1, -3});
R = [zpk([], -1, 1); zpk([], -2, 1)];
asserts.isequal(size(R), [2 1]);
R = zpk([tf(1, [1 1]), tf([1 1], [1 3])]);
asserts.isequal(R.P, {-1, -3});
asserts.isequal(R.K, [1 1]);
asserts.isequal(zpk({[], []}, {-1}, [1 2]).P, {-1, -1});
asserts.checkerror('zpk({[], [], []}, {-1}, [1 2])', _('Zeros, poles and gains must have the same number of outputs and inputs.'));
%=============================================================================
function tf = assignmentFails(sys, value)
  tf = false;
  try
    sys(:, 2) = value;
  catch
    tf = true;
  end
end
%=============================================================================
