%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 8-->
% names and units: one text per channel, in a column
sys = tf({[1 2] [3 4]}, {[1 3] [1 5]});
asserts.isequal(sys.InputName, {''; ''});
asserts.isequal(sys.OutputUnit, {''});
sys.InputName = 'u';
asserts.isequal(sys.InputName, {'u(1)'; 'u(2)'});
sys.InputName = ["a" "b"];
asserts.isequal(sys.InputName, {'a'; 'b'});
sys.InputName(1) = '';
asserts.isequal(numel(sys.InputName), 2);
sys.InputName = {};
sys.InputName(2) = {'v'};
asserts.isequal(sys.InputName, {''; 'v'});
sys.InputName = '';
asserts.isequal(sys.InputName, {''; ''});
sys.InputName{2} = 'b';
asserts.isequal(sys.InputName, {''; 'b'});
%=============================================================================
values = {5, {'a', 'b', 'c'}, {1, 2}};
for k = 1:numel(values)
  isRaised = false;
  try
    sys.InputName = values{k};
  catch
    isRaised = true;
  end
  asserts.istrue(isRaised);
end
asserts.isequal(sys.InputName, {''; 'b'});
%=============================================================================
sys = ss([1 2; 3 4], [1; 1], [1 0], 0);
asserts.isequal(sys.StateName, {''; ''});
sys.StateName(1) = '';
asserts.isequal(sys.StateName, {''; ''});
sys.StateName = {'x1', 'x2'};
asserts.isequal(sys.StateName, {'x1'; 'x2'});
%=============================================================================
sys = zpk(1, 2, 3, 'InputName', 'u');
asserts.isequal(sys.InputName, {'u'});
%=============================================================================
% numerator and denominator keep the same length
sys = tf([1 2], [1 3]);
sys.Numerator{1}(1) = '';
asserts.isequal(sys.Numerator, {[0 2]});
asserts.isequal(sys.Denominator, {[1 3]});
sys.Denominator = [1 2 3 4];
asserts.isequal(sys.Numerator, {[0 0 0 2]});
sys = tf([1 2], [1 3]);
isRaised = false;
try
  sys.Numerator{1} = '';
catch
  isRaised = true;
end
asserts.istrue(isRaised);
%=============================================================================
