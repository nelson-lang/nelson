%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% The global stream follows rng: a new generator or a new seed gives a new
% global stream; a full generator name keeps the spelling given.
%=============================================================================
asserts.isequal(RandStream('Threefry4x64_20').Type, 'Threefry4x64_20');
asserts.isequal(RandStream('MT19937AR').Type, 'MT19937AR');
asserts.isequal(RandStream('Philox4x32_10').Type, 'Philox4x32_10');
asserts.isequal(RandStream('threefry').Type, 'threefry4x64_20');
asserts.isequal(RandStream('THREEFRY').Type, 'threefry4x64_20');
asserts.isequal(RandStream('Twister').Type, 'mt19937ar');
asserts.isequal(RandStream('SimdTwister').Type, 'dsfmt19937');
%=============================================================================
% generator names are matched whatever their case
rng(1, 'Threefry');
asserts.isequal(rng().Type, 'threefry');
asserts.isequal(RandStream.getGlobalStream().Type, 'threefry4x64_20');
%=============================================================================
rng(0, 'threefry');
s1 = RandStream.getGlobalStream();
rng(7, 'philox');
s2 = RandStream.getGlobalStream();
asserts.isequal(s1.Type, 'threefry4x64_20');
asserts.isequal(s2.Type, 'philox4x32_10');
asserts.isfalse(s1 == s2);
rng(5);
s3 = RandStream.getGlobalStream();
asserts.isfalse(s2 == s3);
asserts.isequal(double(s3.Seed), 5);
asserts.istrue(s3 == RandStream.getGlobalStream());
%=============================================================================
% a seed brings the generator back to one stream
s4 = RandStream.create('threefry', 'NumStreams', 4, 'StreamIndices', 3);
RandStream.setGlobalStream(s4);
s = RandStream.getGlobalStream();
asserts.istrue(s == s4);
asserts.isequal([s.NumStreams, s.StreamIndex], [4, 3]);
rng(9);
s5 = RandStream.getGlobalStream();
asserts.isfalse(s4 == s5);
asserts.isequal([s5.NumStreams, s5.StreamIndex, double(s5.Seed)], [1, 1, 9]);
%=============================================================================
% and back to the normal method of the generator
s6 = RandStream.getGlobalStream();
s6.NormalTransform = 'Polar';
asserts.isequal(RandStream.getGlobalStream().NormalTransform, 'Polar');
rng(3);
s7 = RandStream.getGlobalStream();
asserts.isequal(s7.NormalTransform, 'Inversion');
asserts.isfalse(s6 == s7);
%=============================================================================
% a seed keeps the spelling of the generator name
RandStream.setGlobalStream(RandStream('Philox4x32_10'));
rng(4);
asserts.isequal(RandStream.getGlobalStream().Type, 'Philox4x32_10');
rng(4, 'philox');
asserts.isequal(RandStream.getGlobalStream().Type, 'philox4x32_10');
%=============================================================================
rng('default');
asserts.isequal(RandStream.getGlobalStream().Type, 'mt19937ar');
%=============================================================================
