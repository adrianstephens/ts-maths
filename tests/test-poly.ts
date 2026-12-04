/* eslint-disable @typescript-eslint/no-unused-vars */
import { sequence } from '../dist/core';
import { expect, test, assert, verify, approxArray, makeApproxArray } from './test';
import { Polynomial, PolynomialN, legendreTable } from '../dist/polynomial';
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



