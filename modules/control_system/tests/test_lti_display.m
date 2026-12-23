%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
R = lines(evalc('display(zpk(1, 2, 3), ''sys'')'));
asserts.isequal(R, {'sys ='; '  3 (s-1)'; '  -------'; '   (s-2)'; 'Continuous-time zero/pole/gain model.'});
%=============================================================================
sys = tf({1; 2}, {[1 1]; [1 2]}, 'InputName', 'u', 'OutputName', {'a'; 'long'}, 'InputDelay', 2);
REF = {'sys ='
       '  From input "u" to output...'
       '                     1'
       '   a:  exp(-2*s) * -----'
       '                   s + 1'
       '                        2'
       '   long:  exp(-2*s) * -----'
       '                      s + 2'
       'Continuous-time transfer function.'};
asserts.isequal(lines(evalc('display(sys)')), REF);
%=============================================================================
sys = tf(1, [1 1], 'OutputName', 'y', 'Name', 'plant');
REF = {'sys ='
       '  From input to output "y":'
       '    1'
       '  -----'
       '  s + 1'
       'Name: plant'
       'Continuous-time transfer function.'};
asserts.isequal(lines(evalc('display(sys)')), REF);
%=============================================================================
sys = tf([1.23456 123456 -1], [-1 0 0.5]);
REF = {'sys ='
       '  -1.235 s^2 - 123456 s + 1'
       '  -------------------------'
       '          s^2 - 0.5'
       'Continuous-time transfer function.'};
asserts.isequal(lines(evalc('display(sys)')), REF);
%=============================================================================
sys = zpk(0.5, 0.2, 3, 0.1, 'Variable', 'z^-1');
REF = {'sys ='
       '  3 (1-0.5z^-1)'
       '  -------------'
       '   (1-0.2z^-1)'
       'Sample time: 0.1 seconds'
       'Discrete-time zero/pole/gain model.'};
asserts.isequal(lines(evalc('display(sys)')), REF);
%=============================================================================
sys = ss([1 2.5; 3 4], [1; 2], [1 2], 0, 'InputName', 'uu', 'StateName', {'pos'; 'vel'}, 'OutputDelay', 2);
REF = {'sys ='
       '  A ='
       '        pos  vel'
       '   pos    1  2.5'
       '   vel    3    4'
       '  B ='
       '        uu'
       '   pos   1'
       '   vel   2'
       '  C ='
       '       pos  vel'
       '   y1    1    2'
       '  D ='
       '       uu'
       '   y1   0'
       '  Output delays (seconds): 2'
       'Continuous-time state-space model.'};
asserts.isequal(lines(evalc('display(sys)')), REF);
%=============================================================================
asserts.isequal(lines(evalc('display(tf(5), ''sys'')')), {'sys ='; '  5'; 'Static gain.'});
asserts.isequal(lines(evalc('display(ss(), ''sys'')')), {'sys ='; '  Empty state-space model.'});
asserts.istrue(contains(evalc('disp(tf(1, [1 1]))'), 'Numerator: {[0 1]}'));
asserts.isfalse(contains(evalc('disp(tf(1, [1 1]))'), 'NumeratorValue'));
%=============================================================================
function txt = lines(txt)
  % lines that are not empty, without trailing spaces
  txt = deblank(strsplit(strrep(txt, char(13), ''), char(10)))';
  txt = txt(~cellfun('isempty', txt));
end
%=============================================================================
