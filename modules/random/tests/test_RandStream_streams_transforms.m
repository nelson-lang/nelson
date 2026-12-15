%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Streams, substreams and normal transforms of the 'philox', 'threefry' and
% 'combRecursive' streams. Values from the reference.
%=============================================================================
% randn by each NormalTransform, seed 0: values and state after two values
% (the values go through log and exp, so a tolerance allows other math libraries).
s = RandStream('philox', 'Seed', 0, 'NormalTransform', 'Ziggurat');
R = randn(s, 1, 2);
asserts.isequal(s.State, uint32([0 0 2 1 2 3 0]'));
R = [R, randn(s, 1, 4)];
REF = [0.5163069621930274 -0.08593408785188637 0.04978589374310988 ...
  -0.1673040262689858 -0.06024837999402108 -0.8533447921633972];
asserts.isapprox(R, REF, 1e-12);
%=============================================================================
s = RandStream('philox', 'Seed', 0, 'NormalTransform', 'Polar');
R = randn(s, 1, 2);
asserts.isequal(s.State, uint32([0 0 1 1 2 3 0]'));
R = [R, randn(s, 1, 4)];
REF = [-0.9672286026262839 1.4206799406754644 -1.3034125322545074 ...
  -0.1828941599558512 -2.7681190783351477 0.7949840900752136];
asserts.isapprox(R, REF, 1e-12);
%=============================================================================
s = RandStream('philox', 'Seed', 0, 'NormalTransform', 'Inversion');
R = randn(s, 1, 2);
asserts.isequal(s.State, uint32([0 0 1 1 2 3 0]'));
R = [R, randn(s, 1, 4)];
REF = [-0.3436886812566474 0.5172138618911551 -0.9195931967985543 ...
  -0.11318387013193419 -0.15204027229747305 0.04351096265243555];
asserts.isapprox(R, REF, 1e-12);
%=============================================================================
s = RandStream('threefry', 'Seed', 0, 'NormalTransform', 'Ziggurat');
R = randn(s, 1, 2);
asserts.isequal(s.State, uint32([0 0 0 0 0 0 0 0 1 1 3 2 5 4 7 6 0]'));
R = [R, randn(s, 1, 4)];
REF = [0.11001506682445597 0.8878044431341887 0.33737828840163747 ...
  -0.8419337203673932 0.10786964371280462 0.7950814292524432];
asserts.isapprox(R, REF, 1e-12);
%=============================================================================
s = RandStream('threefry', 'Seed', 0, 'NormalTransform', 'Polar');
R = randn(s, 1, 2);
asserts.isequal(s.State, uint32([0 0 0 0 0 0 0 0 1 0 3 2 5 4 7 6 2]'));
R = [R, randn(s, 1, 4)];
REF = [-2.1412631474554447 0.6623536548019106 0.7940709334488777 ...
  1.2536150588579316 0.9796700068122377 -1.0483983704044684];
asserts.isapprox(R, REF, 1e-12);
%=============================================================================
s = RandStream('threefry', 'Seed', 0, 'NormalTransform', 'Inversion');
R = randn(s, 1, 2);
asserts.isequal(s.State, uint32([0 0 0 0 0 0 0 0 1 0 3 2 5 4 7 6 2]'));
R = [R, randn(s, 1, 4)];
REF = [-0.3479080762656756 0.10568210994005903 0.39691253645814273 ...
  0.6543944675769774 -1.8228087077201862 0.9586698482315982];
asserts.isapprox(R, REF, 1e-12);
%=============================================================================
s = RandStream('combRecursive', 'Seed', 0, 'NormalTransform', 'Ziggurat');
R = randn(s, 1, 2);
REF = uint32([2983301323 3314636336 1000216580 2024340234 2300852969 562224924 ...
  2637242579 1747669293 2112977067 2633436652 3518603782 229738972]');
asserts.isequal(s.State, REF);
R = [R, randn(s, 1, 4)];
REF = [-0.1893662928832524 -1.4426400670444892 -0.35916801291507416 ...
  0.8882945826130211 -0.43371852518735393 0.41673786942360647];
asserts.isapprox(R, REF, 1e-12);
%=============================================================================
s = RandStream('combRecursive', 'Seed', 0, 'NormalTransform', 'Polar');
R = randn(s, 1, 2);
REF = uint32([1185177703 130972266 3766412769 6106463 2483823700 3268675521 ...
  2637242579 1747669293 2112977067 2633436652 3518603782 229738972]');
asserts.isequal(s.State, REF);
R = [R, randn(s, 1, 4)];
REF = [1.7149694562910274 -0.36122739394248143 -1.1800142880312516 ...
  -1.149983804883541 -1.0087939022021863 1.8088016744958448];
asserts.isapprox(R, REF, 1e-12);
%=============================================================================
s = RandStream('combRecursive', 'Seed', 0, 'NormalTransform', 'Inversion');
R = randn(s, 1, 2);
REF = uint32([1185177703 130972266 3766412769 6106463 2483823700 3268675521 ...
  2637242579 1747669293 2112977067 2633436652 3518603782 229738972]');
asserts.isequal(s.State, REF);
R = [R, randn(s, 1, 4)];
REF = [0.6038002037886975 -0.12014519315641889 1.5440698543394327 ...
  -0.7190993581947313 -1.9159645836597232 -1.1189524891436013];
asserts.isapprox(R, REF, 1e-12);
%=============================================================================
% Substream: the counter (philox, threefry) or the state 2^76 steps per
% substream (combRecursive) moves; setting it restarts the substream.
s = RandStream('philox', 'Seed', 42);
s.Substream = 3;
asserts.isequal(s.State, uint32([0 0 42 43 46 45 0]'));
R = rand(s, 1, 4);
REF = [0.71441923223367865 0.92970597953618306 0.2281293352398088 0.59420902546657106];
asserts.isequal(R, REF);
asserts.isequal(s.State, uint32([0 0 44 43 46 45 0]'));
s = RandStream('philox', 'Seed', 42);
s.Substream = 1000;
asserts.isequal(s.State, uint32([0 0 42 43 1043 45 0]'));
R = rand(s, 1, 4);
REF = [0.75945538871560203 0.17223895834317379 0.55865306013839056 0.96097790397911342];
asserts.isequal(R, REF);
asserts.isequal(s.State, uint32([0 0 44 43 1043 45 0]'));
s = RandStream('philox', 'Seed', 42);
rand(s, 1, 5);
s.Substream = 2;
asserts.isequal(s.State, uint32([0 0 42 43 45 45 0]'));
%=============================================================================
s = RandStream('threefry', 'Seed', 42);
s.Substream = 3;
asserts.isequal(s.State, uint32([0 0 0 0 0 0 0 0 43 42 45 44 47 48 49 48 0]'));
R = rand(s, 1, 4);
REF = [0.69093181151500316 0.55671672946539918 0.48369869147784456 0.47771546787747093];
asserts.isequal(R, REF);
asserts.isequal(s.State, uint32([0 0 0 0 0 0 0 0 43 43 45 44 47 48 49 48 0]'));
s = RandStream('threefry', 'Seed', 42);
s.Substream = 1000;
asserts.isequal(s.State, uint32([0 0 0 0 0 0 0 0 43 42 45 44 47 1045 49 48 0]'));
R = rand(s, 1, 4);
REF = [0.55672919367006179 0.40493204793624965 0.99992123105648201 0.93281856121693596];
asserts.isequal(R, REF);
asserts.isequal(s.State, uint32([0 0 0 0 0 0 0 0 43 43 45 44 47 1045 49 48 0]'));
s = RandStream('threefry', 'Seed', 42);
rand(s, 1, 5);
s.Substream = 2;
asserts.isequal(s.State, uint32([0 0 0 0 0 0 0 0 43 42 45 44 47 47 49 48 0]'));
%=============================================================================
s = RandStream('combRecursive', 'Seed', 42);
s.Substream = 3;
REF = uint32([3972287138 1539680546 338874379 1561900508 2078144987 960965189 ...
  3972287138 1539680546 338874379 1561900508 2078144987 960965189]');
asserts.isequal(s.State, REF);
R = rand(s, 1, 4);
REF = [0.0078111386946510203 0.4098480338340974 0.41588872260522086 0.71828889045196986];
% The final conversion to double can differ by one ULP between platforms.
asserts.isapprox(R, REF, eps);
REF = uint32([102142730 2637661033 2574971610 2788849498 3847601039 1515201057 ...
  3972287138 1539680546 338874379 1561900508 2078144987 960965189]');
asserts.isequal(s.State, REF);
s = RandStream('combRecursive', 'Seed', 42);
s.Substream = 1000;
REF = uint32([967274515 3992169914 3007062786 2777377850 3427909977 3421776478 ...
  967274515 3992169914 3007062786 2777377850 3427909977 3421776478]');
asserts.isequal(s.State, REF);
R = rand(s, 1, 4);
REF = [0.17252031438499293 0.50681527313367314 0.29196587137517421 0.40163419399718675];
asserts.isapprox(R, REF, eps);
REF = uint32([3196190363 2426813329 3604964007 1696716375 701807908 4147986510 ...
  967274515 3992169914 3007062786 2777377850 3427909977 3421776478]');
asserts.isequal(s.State, REF);
s = RandStream('combRecursive', 'Seed', 42);
rand(s, 1, 5);
s.Substream = 2;
REF = uint32([3037987324 223295657 479429584 2348700157 3708691414 1907918832 ...
  3037987324 223295657 479429584 2348700157 3708691414 1907918832]');
asserts.isequal(s.State, REF);
%=============================================================================
% Streams: key word 0 = index - 1 (philox, threefry), 2^127 steps per stream
% (combRecursive).
st = RandStream.create('philox', 'NumStreams', 3, 'StreamIndices', 2, 'Seed', 5);
st.Substream = 3;
asserts.isequal(st.State, uint32([1 0 5 6 9 8 0]'));
REF = [0.074253859449039492 0.71491124334144696 ...
  0.38668503196591714 0.6937856705225941 0.3897528959842636];
asserts.isequal(rand(st, 1, 5), REF);
c = RandStream.create('philox', 'NumStreams', 2, 'Seed', 1, 'CellOutput', true);
asserts.isequal(c{2}.State, uint32([1 0 1 2 3 4 0]'));
asserts.isequal(c{2}.StreamIndex, 2);
%=============================================================================
st = RandStream.create('threefry', 'NumStreams', 3, 'StreamIndices', 2, 'Seed', 5);
st.Substream = 3;
asserts.isequal(st.State, uint32([0 1 0 0 0 0 0 0 6 5 8 7 10 11 12 11 0]'));
REF = [0.82709977915547672 0.6160226503887043 ...
  0.039383514833331794 0.76987124443704924 0.77906954312192223];
asserts.isequal(rand(st, 1, 5), REF);
c = RandStream.create('threefry', 'NumStreams', 2, 'Seed', 1, 'CellOutput', true);
asserts.isequal(c{2}.State, uint32([0 1 0 0 0 0 0 0 2 1 4 3 6 5 8 7 0]'));
asserts.isequal(c{2}.StreamIndex, 2);
%=============================================================================
st = RandStream.create('combRecursive', 'NumStreams', 3, 'StreamIndices', 2, 'Seed', 5);
st.Substream = 3;
REF = uint32([2181730939 873274579 1050528324 3227916820 2024541713 3592078614 ...
  2181730939 873274579 1050528324 3227916820 2024541713 3592078614]');
asserts.isequal(st.State, REF);
REF = [0.43507700305796587 0.1224861999329369 ...
  0.93271229639339903 0.76004135252986083 0.88003291137550066];
asserts.isapprox(rand(st, 1, 5), REF, eps);
c = RandStream.create('combRecursive', 'NumStreams', 2, 'Seed', 1, 'CellOutput', true);
REF = uint32([779171072 3211358684 1339722322 2919039522 4191212823 4276940544 ...
  779171072 3211358684 1339722322 2919039522 4191212823 4276940544]');
asserts.isequal(c{2}.State, REF);
asserts.isequal(c{2}.StreamIndex, 2);
%=============================================================================
% The second value of a polar pair is kept outside the state: State and
% Substream changes keep it, reset drops it, only 'Polar' uses it.
for g = {'philox', 'threefry', 'combRecursive'}
  s = RandStream(g{1}, 'Seed', 0, 'NormalTransform', 'Polar');
  X = randn(s, 1, 6);
  s = RandStream(g{1}, 'Seed', 0, 'NormalTransform', 'Polar');
  randn(s, 1, 3);
  asserts.isequal(randn(s, 'single'), single(X(4)));
  s = RandStream(g{1}, 'Seed', 0, 'NormalTransform', 'Polar');
  C = randn(s, 1, 3, 'like', 1i);
  asserts.isequal([real(C); imag(C)], reshape(X, 2, 3) / sqrt(2));
  s = RandStream(g{1}, 'Seed', 0, 'NormalTransform', 'Polar');
  randn(s);
  s.State = s.State;
  asserts.isequal(randn(s), X(2));
  s = RandStream(g{1}, 'Seed', 0, 'NormalTransform', 'Polar');
  randn(s);
  reset(s);
  asserts.isequal(randn(s), X(1));
  s = RandStream(g{1}, 'Seed', 0, 'NormalTransform', 'Polar');
  randn(s);
  s.Substream = 1;
  asserts.isequal(randn(s), X(2));
  s = RandStream(g{1}, 'Seed', 0, 'NormalTransform', 'Polar');
  randn(s);
  rand(s);
  asserts.isequal(randn(s), X(2));
  s = RandStream(g{1}, 'Seed', 0, 'NormalTransform', 'Polar');
  randn(s);
  s.NormalTransform = 'Ziggurat';
  asserts.isfalse(randn(s) == X(2));
  s.NormalTransform = 'Polar';
  asserts.isequal(randn(s), X(2));
end
%=============================================================================
% The global stream: its transform and kept value move to the global generator.
previous = RandStream.getGlobalStream();
for g = {'philox', 'combRecursive'}
  s = RandStream(g{1}, 'Seed', 0, 'NormalTransform', 'Polar');
  X = randn(s, 1, 6);
  s = RandStream(g{1}, 'Seed', 0, 'NormalTransform', 'Polar');
  randn(s);
  RandStream.setGlobalStream(s);
  asserts.isequal(randn(), X(2));
  asserts.isequal(randn(1, 3), X(3:5));
  s = RandStream(g{1}, 'Seed', 0, 'NormalTransform', 'Polar');
  RandStream.setGlobalStream(s);
  randn();
  s.State = s.State;
  asserts.isequal(randn(), X(2));
  reset(s);
  asserts.isequal(randn(), X(1));
  rng(0, g{1});
  gs = RandStream.getGlobalStream();
  gs.NormalTransform = 'Polar';
  asserts.isequal(randn(1, 3), X(1:3));
  rng(0);
  asserts.isfalse(isequal(randn(1, 3), X(1:3)));
end
RandStream.setGlobalStream(previous);
%=============================================================================
