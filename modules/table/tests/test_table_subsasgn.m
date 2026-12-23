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
% dot
%=============================================================================
name = {'Harry'; 'Mark'; 'Steven'};
age = [23; 54; 13];
Employed = logical([1; 0; 1]);
T = table(name, age, Employed, 'RowNames', {'A'; 'B'; 'C'});
T.name = [1; 2; 3];
asserts.isequal(T.name, [1; 2; 3]);
%=============================================================================
asserts.checkerror('T.name = [1, 2, 3];', _('Value assignment must have the same number of rows as the table.'));
asserts.checkerror('T.name = [1; 2; 3; 4];', _('Value assignment must have the same number of rows as the table.'));
%=============================================================================
name = {'Harry'; 'Mark'; 'Steven'};
age = [23; 54; 13];
Employed = logical([1; 0; 1]);
T = table(name, age, Employed, 'RowNames', {'A'; 'B'; 'C'});
T.name = [];
asserts.isequal(T.Properties.VariableNames, {'age', 'Employed'});
%=============================================================================
% brace
%=============================================================================
name = {'Harry'; 'Mark'; 'Steven'};
age = [23; 54; 13];
Employed = logical([1; 0; 1]);
T = table(name, age, Employed, 'RowNames', {'A'; 'B'; 'C'});
T{:, 'name'} = {'Ha'; 'Ma'; 'St'};
asserts.isequal(T.name, {'Ha'; 'Ma'; 'St'});
%=============================================================================
asserts.checkerror("T{:, 'name'} = {'Ha';'Ma';'St';'f'}", _('Value assignment must be same size as existing value.'));
%=============================================================================
name = {'Harry'; 'Mark'; 'Steven'};
age = [23; 54; 13];
Employed = logical([1; 0; 1]);
T = table(name, age, Employed, 'RowNames', {'A'; 'B'; 'C'});
T{2:3, 'name'} = {'A1'; 'A2'};
asserts.isequal(T.name, {'Harry'; 'A1'; 'A2'});
%=============================================================================
name = {'Harry'; 'Mark'; 'Steven'};
age = [23; 54; 13];
Employed = logical([1; 0; 1]);
T = table(name, age, Employed, 'RowNames', {'A'; 'B'; 'C'});
asserts.checkerror("T{'A',:}=[]", _('To delete rows or variables by assigning [], use () subscripting instead of {}.'));
%=============================================================================
T = table([1; 2; 3; 4; 5], [5; 10; 15; 20; 25], [150; 300; 450; 600; 750]);
X = T.Var1;
Y = T.Var1(1:3);
T.Var1 = T.Var1 .* 10;
X = T{:, ["Var1", "Var2"]};
Y = T{1:3, ["Var1", "Var2"]};
T10 = T{:, ["Var1", "Var2"]} .* 10;
T{:, ["Var1", "Var2"]} = T10;
REF = table([100; 200; 300; 400; 500], [50; 100; 150; 200; 250], [150; 300; 450; 600; 750]);
asserts.isequal(T, REF);
%=============================================================================
% Parentheses
%=============================================================================
name = {'Harry'; 'Mark'; 'Steven'};
age = [23; 54; 13];
Employed = logical([1; 0; 1]);
T = table(name, age, Employed, 'RowNames', {'A'; 'B'; 'C'});
asserts.checkerror("T('name',:)", sprintf(_('Unrecognized table row name ''%s''.'), 'name'));
%=============================================================================
name = {'Harry'; 'Mark'; 'Steven'};
age = [23; 54; 13];
Employed = logical([1; 0; 1]);
T = table(name, age, Employed, 'RowNames', {'A'; 'B'; 'C'});
T.firstName = ["Al"; "Bob"; "Cat"];
R = evalc('T');
REF = '
T =

  3×4 table

            name       age    Employed    firstName
         __________    ___    ________    _________

    A    {''Harry'' }    23      true         "Al"   
    B    {''Mark''  }    54      false        "Bob"  
    C    {''Steven''}    13      true         "Cat"  

';
asserts.isequal(R, REF);
%=============================================================================
name = {'Harry'; 'Mark'; 'Steven'};
age = [23; 54; 13];
Employed = logical([1; 0; 1]);
T = table(name, age, Employed, 'RowNames', {'A'; 'B'; 'C'});
T('A', :) = [];
name = {'Mark'; 'Steven'};
age = [54; 13];
Employed = logical([0; 1]);
REF = table(name, age, Employed, 'RowNames', {'B'; 'C'});
asserts.isequal(T, REF);
%=============================================================================
name = {'Harry'; 'Mark'; 'Steven'};
age = [23; 54; 13];
Employed = logical([1; 0; 1]);
T = table(name, age, Employed, 'RowNames', {'A'; 'B'; 'C'});
T({'A', 'C'}, :) = [];
name = {'Mark'};
age = [54];
Employed = logical([0]);
REF = table(name, age, Employed, 'RowNames', {'B'});
asserts.isequal(T, REF)
%=============================================================================
name = {'Harry'; 'Mark'; 'Steven'};
age = [23; 54; 13];
Employed = logical([1; 0; 1]);
T = table(name, age, Employed, 'RowNames', {'A'; 'B'; 'C'});
T(:, 'name') = [];
age = [23; 54; 13];
Employed = logical([1; 0; 1]);
REF = table(age, Employed, 'RowNames', {'A'; 'B'; 'C'});
asserts.isequal(T, REF);
%=============================================================================
name = {'Harry'; 'Mark'; 'Steven'};
age = [23; 54; 13];
Employed = logical([1; 0; 1]);
T = table(name, age, Employed, 'RowNames', {'A'; 'B'; 'C'});
asserts.checkerror("T('A','name')=[]", _("At least one subscript must be ':' when you delete rows or variables by assigning []."));
%=============================================================================
name = {'Harry'; 'Mark'; 'Steven'};
age = [23; 54; 13];
Employed = logical([1; 0; 1]);
T = table(name, age, Employed, 'RowNames', {'A'; 'B'; 'C'});
TB = T('B', :);
T('A', :) = TB;
name = {'Mark'; 'Mark'; 'Steven'};
age = [54; 54; 13];
Employed = logical([0; 0; 1]);
T_REF = table(name, age, Employed, 'RowNames', {'A'; 'B'; 'C'});
asserts.isequal(T, T_REF);
%=============================================================================
LastName = {'Sanchez'; 'Johnson'; 'Li'; 'Diaz'; 'Brown'};
Age = [38; 43; 38; 40; 49];
Smoker = logical([1; 0; 1; 0; 1]);
Height = [71; 69; 64; 67; 64];
Weight = [176; 163; 131; 133; 119];
BloodPressure = [124 93; 1 2; 125 83; 117 75; 122 80];
T_REF = table(Age, Height, Weight, BloodPressure);
LastName = {'Sanchez'; 'Johnson'; 'Li'; 'Diaz'; 'Brown'};
Age = [38; 43; 38; 40; 49];
Smoker = logical([1; 0; 1; 0; 1]);
Height = [71; 69; 64; 67; 64];
Weight = [176; 163; 131; 133; 119];
BloodPressure = [124 93; 109 77; 125 83; 117 75; 122 80];
T = table(Age, Height, Weight, BloodPressure);
T{2, 4} = [1 2];
asserts.isequal(T, T_REF);
%=============================================================================
InsectSpecies = {'Monarch Butterfly'; 'Seven-spot Ladybird'; 'Orchid Mantis'; 'American Bumblebee'; 'Blue Dasher Dragonfly'};
InsectOrder = {'Lepidoptera'; 'Coleoptera'; 'Mantodea'; 'Hymenoptera'; 'Odonata'};
InsectFamily = {'Nymphalidae'; 'Coccinellidae'; 'Hymenopodidae'; 'Apidae'; 'Libellulidae'};
PredatoryInsect = logical([0; 1; 1; 0; 1]);
T = table(InsectOrder, InsectFamily, PredatoryInsect);
T.Properties.RowNames = InsectSpecies;
InsectSpecies = {'bug 1'; 'bug 2'; 'bug 3'; 'bug 4'; 'bug 5'};
T.Properties.RowNames = InsectSpecies;
%=============================================================================

%=============================================================================
% only [] deletes a variable, the other empty values must fit the height
msg = _('Value assignment must have the same number of rows as the table.');
text = ["a"; "b"; "c"];
names = {'Var1', 'S'};
for A = {table([1; 2; 3], text, 'VariableNames', names), timetable(seconds([1; 2; 3]), [1; 2; 3], text, 'VariableNames', names)}
  T = A{1};
  for value = {'', {}, "", single([]), strings(0, 0), zeros(0, 3)}
    v = value{1};
    asserts.checkerror('T.Var1 = v;', msg);
    asserts.checkerror('T.New = v;', msg);
  end
  asserts.checkerror('T.Var1 = '''';', msg);
  asserts.checkerror('T.(1) = '''';', msg);
  T.S(2) = '';
  asserts.isequal(T.S, ["a"; ""; "c"]);
  asserts.checkerror('T.Var1(2) = '''';', _('Size mismatch in assignment A(I1,I2,...,In) = B.'));
  T.M = [1 2; 3 4; 5 6];
  asserts.checkerror('T.M(:, 2) = '''';', _('Size mismatch in assignment A(I1,I2,...,In) = B.'));
  asserts.checkerror('e = ''''; T.M(:, 2) = e;', _('Size mismatch in assignment A(I1,I2,...,In) = B.'));
  asserts.isequal(size(T.M), [3 2]);
  asserts.checkerror('T{2, ''S''} = '''';', _('Value assignment must be same size as existing value.'));
  asserts.checkerror('T{2, ''S''} = [];', _('To delete rows or variables by assigning [], use () subscripting instead of {}.'));
  % a new width is allowed
  T.Var1 = [1 2; 3 4; 5 6];
  asserts.isequal(T.Var1, [1 2; 3 4; 5 6]);
  T.Var1 = zeros(3, 0);
  asserts.isequal(size(T.Var1), [3 0]);
end
T = table;
T.A = '';
asserts.isequal(size(T), [0 1]);
asserts.isequal(class(T.A), 'char');
%=============================================================================
