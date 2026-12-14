/* eslint-disable @typescript-eslint/no-unused-vars */
import { sequence } from '../dist/core';
import { expect, test, assert, verify, approxArray, makeApproxArray } from './test';
import { Polynomial, PolynomialN, legendreTable, bernstein, unitIntervalRoots } from '../dist/polynomial';
import {rational, rationalB} from '../dist/rational';
import * as big from '../../big/dist/index';

function toleranceForDegree(deg: number, offset = -55, scale = 2.5) {
	return Math.pow(2, deg * scale + offset);
}


test('sparse', () => {
	function makePoly(i: number, gap: number) {
		return Polynomial([-i, ...Array.from({length: gap - 1}, () => 0), 1]);
	}
	function testGap(gap: number) {
		let poly = Polynomial<number>([1]);
		for (let j = 1; j < 5; ++j) {
			poly = poly.mul(makePoly(j, gap));
			console.log(String(poly));
			const roots = poly.realRoots();
			// each root is the gap-th root of 1..j -- not of the constant itself -- and the gap of an even
			// gap brings its negative along too, an odd gap's negative roots not being real
			const root = (i: number) => Math.pow(i, 1 / gap);
			const expected = gap % 2
				? sequence(j, 1).map(root)
				: [...sequence(j, 1).map(i => -root(i)).reverse(), ...sequence(j, 1).map(root)];
			verify(roots.map(r=>+r), expected, makeApproxArray(2e-7));
		}
	}
	testGap(2);
	testGap(3);
	testGap(4);
	testGap(10);
});

test('Gauss-Legendre tables integrate polynomials to degree 2n-1 exactly', () => {
	for (const n of [2, 3, 5, 8]) {
		const table = legendreTable(n);
		assert(table.length === n, `${n} nodes`);
		for (let k = 0; k < 2 * n; k++) {
			const sum = table.reduce((s, [x, w]) => s + w * x ** k, 0);
			assert(Math.abs(sum - (k & 1 ? 0 : 2 / (k + 1))) < 1e-12, `n = ${n}: x^${k} gives ${sum}`);
		}
	}
});

test('a quadratic whose roots differ hugely in size has both to full precision', () => {
	// t² + 1e8 t + 1: the small root is -1 / 1e8 to within 1e-16 relatively; their difference loses it to cancellation
	for (const [k, want] of [[[1, 1e8, 1], [-1e8, -1e-8]], [[1, -1e8, 1], [1e-8, 1e8]], [[-2, 1, 1], [-2, 1]]] as [number[], number[]][]) {
		const got = Polynomial(k).realRoots();
		assert(got.length === 2 && got.every((r, i) => Math.abs(r - want[i]) <= 1e-15 * Math.abs(want[i])), `${k}: ${got}, want ${want}`);
	}
});

test('a quartic whose top coefficients are tiny keeps its roots', () => {
	// (t - 1/6)(t - 5/6) times 1 + 1e-5 t², roughly: made monic its coefficients are ~1e5, and the resolvent cubic's largest root ~1e-15
	const k = [-0.6249997890625094, 4.499999437499696, -4.500009562493887, 0.00002024998801375584, -0.000010124993673227925];
	const got = Polynomial(k).realRoots();
	assert(got.length === 2 && got.every(r => Math.abs(Polynomial(k).evaluate(r)) < 1e-9) && Math.abs(got[0] - 1 / 6) < 1e-6 && Math.abs(got[1] - 5 / 6) < 1e-6, `${got}`);
	// a real root ~3.5e5 beside one at 0.5 and a complex pair (the nearest point of an arc's quartic): Ferrari alone put it at 0.22
	const k2 = [-0.749997834927433, 2.2500021650350677, -2.250006495161452, 1.5000086602340181, -0.0000043301263842836275];
	const got2 = Polynomial(k2).realRoots();
	assert(got2.length === 2 && Math.abs(got2[0] - 0.4999978349368) < 1e-9 && Math.abs(got2[1] / 346410.712282703 - 1) < 1e-12, `${got2}`);
});

test('a cubic with one root huge beside the others, or a double root, has them all', () => {
	// the small roots come from dividing out the huge one, which the formula alone loses to cancellation; a double root is not a triple
	const cases: [number[], number[]][] = [
		[[-0.4166666666563076, 2.9999999999895604, -3.0000000006990106, 1.3944087472034516e-9], [1 / 6, 5 / 6, 2151449498.0910258]],
		[[2, -3, 0, 1], [-2, 1]], [[-2, 5, -4, 1], [1, 2]], [[-1, 3, -3, 1], [1]],
	];
	for (const [k, want] of cases) {
		const got = Polynomial(k).realRoots();
		assert(got.length === want.length && got.every((r, i) => Math.abs(r - want[i]) <= 1e-7 * Math.max(1, Math.abs(want[i]))), `${k}: ${got}, want ${want}`);
	}
});

test('Sturm isolation ends where halving cannot split a cluster, and keeps only real roots', () => {
	// a planar fold polynomial: rounding in the Sturm sequence counted two roots between adjacent floats near 0.2859 (a complex pair
	// within 1.6e-10 relatively of the axis), and halving spun forever; exactly, it has no roots in [0, 1]
	const k = [1174668311507998500,-31407196076637086000,380911423218158530000,-2.763369931684133e+21,1.332070547019067e+22,-4.484186627024469e+22,1.0787444680413446e+23,-1.865821078934137e+23,2.301007378943191e+23,-1.9730525862560226e+23,1.1171757094715255e+23,-3.7539572378537485e+22,5.668082799341909e+21];
	const got = Polynomial(k).realRoots().filter(t => t >= 0 && t <= 1);
	assert(got.length === 0, `${got}`);
});

test('Bernstein coefficients bound a polynomial over [0, 1], and its roots there come from halving them', () => {
	// a cubic's Bernstein coefficients are its bezier control values
	const cubic = (p0: number, p1: number, p2: number, p3: number) => [p0, 3 * (p1 - p0), 3 * (p2 - 2 * p1 + p0), p3 - 3 * p2 + 3 * p1 - p0];
	assert(bernstein(cubic(1, -2, 5, 3)).every((b, i) => Math.abs(b - [1, -2, 5, 3][i]) < 1e-14), `${bernstein(cubic(1, -2, 5, 3))}`);
	const product = (rs: number[], lead = 1) => rs.reduce((p, r) => p.mul(Polynomial([-r, 1])), Polynomial([lead]));
	const same = (got: number[], want: number[], tol: number, floor = 1) => got.length === want.length && got.every((r, i) => Math.abs(r - want[i]) <= tol * Math.max(Math.abs(want[i]), floor));
	const cases: [number[], number[], number][] = [
		[[0.1, 0.2, 0.7], [0.1, 0.2, 0.7], 1e-14],
		[[-0.5, 0.3, 1.5], [0.3], 1e-14],
		[[0, 0.5, 1], [0, 0.5, 1], 1e-14],						// at the ends and at the first halving
		[[0.3, 0.3000001, 0.9], [0.3, 0.3000001, 0.9], 1e-9],	// close together: p' ~6e-8 there, so rounding moves them ~1e-9
		[[1e-9, 0.6], [1e-9, 0.6], 1e-15],					// relative to each, below 1
	];
	for (const [rs, want, tol] of cases) {
		const got = unitIntervalRoots(product(rs));
		assert(same(got, want, tol, 1e-12), `roots ${rs}: ${got}`);
	}
	// a double root: rounding the coefficients by 1e-17 moves it by ~3e-9, maybe into two roots or none (here two, as realRoots has)
	const double = unitIntervalRoots(product([0.25, 0.25, 0.8]));
	assert(double.length >= 2 && double.every(r => Math.abs(r - 0.25) < 1e-8 || Math.abs(r - 0.8) < 1e-14) && Math.abs(double[double.length - 1] - 0.8) < 1e-14, `double: ${double}`);
	// no roots in [0, 1], nor in the zero polynomial or a constant; a tiny leading coefficient (the root near 0.5 and one ~1e9 away)
	assert(unitIntervalRoots(Polynomial([1, 0, 1])).length === 0 && unitIntervalRoots([0, 0]).length === 0 && unitIntervalRoots([3]).length === 0, 'none');
	const tiny = unitIntervalRoots(product([0.5, 1e9], 1e-9));
	assert(same(tiny, [0.5], 1e-15), `tiny lead: ${tiny}`);
	// against realRoots, on random cubics' curvature-like polynomials of degree 12
	let seed = 1;
	const rnd = () => (seed = (seed * 16807) % 2147483647) / 2147483647;
	for (let i = 0; i < 300; i++) {
		const p = Polynomial(Array.from({length: 13}, () => rnd() * 2 - 1));
		const want = p.realRoots().filter(t => t >= 0 && t <= 1), got = unitIntervalRoots(p);
		assert(same(got, want, 1e-9), `${p.c}: ${got}, realRoots ${want}`);
	}
});

test('roots', () => {
	let poly = Polynomial<number>([1]);
	for (let j = 1;  j < 20; ++j) {
		poly = poly.mul(Polynomial([-j, 1]));
		console.log(String(poly));
		//const rroots = poly.rationalRoots();
		const roots = poly.realRoots();
		verify(roots, sequence(j, 1), makeApproxArray(toleranceForDegree(j)));
	}
});

test('roots of rational', () => {
	let poly = Polynomial([rational(1)]);
	for (let j = 1;  j < 10; ++j) {
		poly = poly.mul(Polynomial([rational(-j), rational(1)]));
		//const rroots = poly.rationalRoots();
		console.log(String(poly));
		const roots = poly.realRoots();
		verify(roots.map(r=>+r), sequence(j, 1), makeApproxArray(2e-7));
	}
});

test('roots of big rational', () => {
	let poly = Polynomial([rationalB.from(1)]);
	for (let j = 1;  j < 6; ++j) {
		poly = poly.mul(Polynomial([rationalB.from(-j), rationalB.from(1)]));
		console.log(String(poly));
		const roots = poly.realRoots();
		verify(roots.map(r=>+r), sequence(j, 1), makeApproxArray(2e-7));
	}
});

test('rational roots', () => {
	let poly = Polynomial<bigint>([1n]);
	for (let j = 1; j < 20; ++j) {
		poly = poly.mul(Polynomial([BigInt(-j), 8n]));
		console.log(String(poly));
		const roots = poly.rationalRoots();
		verify(roots.map(r=>Number(r)), sequence(j, 0.125, 0.125), makeApproxArray(2e-7));
	}
});

test('roots of big', () => {
	let poly = Polynomial([big.float.from(1)]);
	let rpoly = Polynomial([rational.from(1)]);
	for (let j = 1; j <= 8; ++j) {
		poly = poly.mul(Polynomial([big.float.from(-j, 128).div(10), big.float.from(1)]));
		rpoly = rpoly.mul(Polynomial([rational.from(-j).div(rational.from(10)), rational.from(1)]));
	}
	const rroots0 = rpoly.rationalRoots();
	const rroots1 = poly.rationalRoots();

	poly = Polynomial([big.float.from(1)]);

	for (let j = 1; j < 10; ++j) {
		poly = poly.mul(Polynomial([big.float.from(-j, 128).div(10), big.float.from(1)]));
		const rroots = poly.rationalRoots();
		const roots = poly.realRoots();
		const expected = sequence(j, 0.1, 0.1);
		verify(rroots!.map(r=>Number(r)), expected, makeApproxArray(2e-7));
		verify(roots.map(r=>+r), expected, makeApproxArray(2e-7));
	}
});



