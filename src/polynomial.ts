/* eslint-disable custom/no-single-use-local */
/* eslint-disable no-restricted-syntax */
import {
	claim,			super2, builtinNumber, hasStatic,	arrayOf,	arrayEntry,	isInstanceMaker, 
	arithmeticOps,	hasop0,	hasop, canop, 
	scalar, scalarExt,	isScalar, isScalarExt,
	asScalarT, sign, compare,
} from './core.js';

import real from './real.js';
import integer from './integer.js';
import big from './big.js';
import gen from './gen.js';
import complex, { complexT, complexFor, complexOps } from './complex.js';
import rational, { rationalB, rationalT, rationalOps, canMakeRationalOps } from './rational.js';
import { factorisationI, factorisationB } from './prime.js';

import { toSuperscript } from './string.js';

export {PolyMod, PolyModFactory, Extension,	factorType,
	factorOverQ, factorOverK, factorOverK_Q, factorOverK_I, factorSquareFreeOverK_Q, factorSquareFreeOverK_I,
	interpolate, resultant, discriminant, sylvesterMatrix, partialFractions
} from './factors.js';

const sqrt3	= Math.sqrt(3);
const defaultEpsilon = 1e-9;

export type WithMultiplicity<T> = {
	factor:			T;
	multiplicity:	number;
}

export type Factor<T> = WithMultiplicity<Polynomial<T>>;

//-----------------------------------------------------------------------------
//	Interfaces
//-----------------------------------------------------------------------------
export type coeffOps<T,S = any>	= arithmeticOps<T, S> & (hasop<'mag'> | hasop<'sign'>);
export type polyNType	= number | coeffOps<any>;
export type polyType	= polyNType | bigint;
export type polyIType<T extends polyType> = T extends number|rational ? number : T extends bigint|rationalB|canMakeRationalOps<any> ? bigint : never;

type normalized<T>		= T extends bigint ? rationalB : T;
type realRoot<T>		= T extends number ? number : T extends bigint ? rationalB : T extends scalar<any> ? T : never;
type rationalRoot<T>	= T extends number ? rational : T extends bigint ? rationalB : T extends rational ? rational : T extends rationalB ? rationalB : T extends canMakeRationalOps<any> ? rationalB : never;

interface evaluatable<T, U extends evaluatable<T, U> = any> extends hasop<'add'|'mul'|'scale', U, T> {
	from(t: T): U;
}

// Interface for normalized polynomials with implicit leading coefficient of 1
export interface PolynomialN<C> {
	c:		C[];
	is<U extends C>(g: (x: C) => x is U):			this is PolynomialN<U>;
	is<U extends polyType>(g: (x: any) => x is U): this is PolynomialN<U>;

	degree():						number;
	dup(): 							PolynomialN<C>;
	evaluate(t: C): C;
	//evaluate(this: PolynomialN<number>, t: number): number;
	//evaluate(this: PolynomialN<number>, t: complex): complex;
	//evaluate(this: PolynomialN<bigint>, t: bigint): bigint;
	//evaluate(this: PolynomialN<bigint>, t: rationalB): rationalB;
	evaluate<T extends coeffOps<T>>(this: PolynomialN<T>, t: T): T;
	evaluate<U extends evaluatable<C, U>>(t: U): U;
	evaluate(t: number): C;		// for vector coefficients in a scalar variable

	sign():							number;
	abs():							PolynomialN<C>;
	deriv():						Polynomial<C>;
	mul(b: PolynomialN<C>):			PolynomialN<C>;
	div(b: PolynomialN<C>):			PolynomialN<C>;
	rationalRoots():				rationalRoot<C>[];
	realRoots(epsilon?: number):	realRoot<C>[];
	allRoots(epsilon?: number):		complexFor<C>[];

	unmonic():						Polynomial<C>;
	toString(x?: string, debug?: boolean): string;
}

// Interface for regular polynomials
export interface Polynomial<C> extends PolynomialN<C> {
	create(c: C[]):					Polynomial<C>;
	is<U extends C>(g: (x: C) => x is U):			this is Polynomial<U>;
	is<U extends polyType>(g: (x: any) => x is U): this is Polynomial<U>;
	leadCoeff():					C;
	
	from(x: C|number|bigint):		Polynomial<C>;
	dup():							Polynomial<C>;
	neg():							Polynomial<C>;
	abs():							Polynomial<C>;
	add(b: C | Polynomial<C>):		Polynomial<C>;
	sub(b: C | Polynomial<C>):		Polynomial<C>;
	scale(b: C|number):				Polynomial<C>;
	rscale(b: C):					Polynomial<C>;
	mul(b: Polynomial<C>):			Polynomial<C>;
	divmod(b: Polynomial<C>):		Polynomial<C>;
	div(b: Polynomial<C>):			Polynomial<C>;
	ipow(b: number):				Polynomial<C>;
	compare(b: Polynomial<C>):		number;
	eq(b: Polynomial<C>):			boolean;
	lt(b: Polynomial<C>):			boolean;

	selfAdd(b: C | Polynomial<C>):	void;
	selfSub(b: C | Polynomial<C>):	void;
	selfScale(b: C):				void;
	selfRscale(b: C):				void;
	pseudoDivmod(b: Polynomial<C>):	Polynomial<C>;

	syntheticDiv(b: C|rationalRoot<C>):		C;
	content():						C | undefined;
	shift(n: number):				Polynomial<C>;
	
	normalise(epsilon?: number):	PolynomialN<normalized<C>>;
	map<U extends polyType>(func: (c: C, i: number) => U): Polynomial<U>;
	toString(x?: string, debug?: boolean): string;
}

export function sparseClean<T>(a: T[]) {
	for (const i in a)
		if (a[i] === undefined)
			delete a[i];
	return a;
}

// Overloads to ensure numeric literal arrays like `[-1, 1]` resolve to `Polynomial<number>`
//export function PolynomialN(c: readonly number[]): PolynomialN<number>;
//export function PolynomialN<T extends coeffOps<T>>(c: T[]): PolynomialN<T>;
//export function PolynomialN(c: readonly any[]) {
export function PolynomialN<T extends polyNType>(c: T[]): PolynomialN<T> {
	for (const i in c) {
		switch (typeof c[i]) {
			case 'number':
				return new polynomialN((c as number[])) as any;
			default:
				return new polynomialNT(c as any) as any;
		}
	}
	return undefined as never;
}

// Overloads to ensure numeric literal arrays like `[-1, 1]` resolve to `Polynomial<number>`
//export function Polynomial(c: readonly number[]): Polynomial<number>;
//export function Polynomial(c: readonly bigint[]): Polynomial<bigint>;
//export function Polynomial<T extends coeffOps<T, any>>(c: T[]): Polynomial<T>;
//export function Polynomial<T extends polyType>(c: T[]): Polynomial<T extends number ? number : T>;
//export function Polynomial(c: readonly any[]) {
export function Polynomial<T extends polyType>(c: T[]): Polynomial<T> {
	for (const i in c) {
		switch (typeof c[i]) {
			case 'number':
				return new polynomial((c as number[])) as any;
			case 'bigint':
				return new polynomialB(c as bigint[]) as any;
			default:
				return new polynomialT(c as any) as any;
		}
	}
	return undefined as never;
}

type polycons<T> = new(c: T[])=>Polynomial<T>;
const overs: Record<string, Map<polycons<any>, polycons<any>>> = {};

function over<T>(klass: polycons<T>, v: string) {
	const	o = overs[v] ??= new Map<polycons<any>, polycons<any>>();
	let		c = o.get(klass);

	if (!c) {
		c = class extends klass {
			toString() { return super.toString(v); }
			map<U extends polyType>(func: (c: T, i: number) => U): Polynomial<U> {
				return PolynomialOver(v, sparseClean(this.c.map(func)));
			}

		};// as new(c: T[]) => Polynomial<T>;
		o.set(klass, c);
	}
	
	return c;
}


export function PolynomialOver<T extends polyType>(v: string, c: T[]): Polynomial<T> {
	for (const i in c) {
		switch (typeof c[i]) {
			case 'number':
				return new (over(polynomial, v))((c as number[])) as any;
			case 'bigint':
				return new (over(polynomialB, v))(c as bigint[]) as any;
			default:
				return new (over(polynomialT, v))(c as any) as any;
		}
	}
	return undefined as never;
}


export function setPolyVariable<T extends polyType>(p: Polynomial<T>, v: string) {
	return Object.assign(p, {
		toString() { return super2(p, 'toString', v); }
	});
}

function integerPolynomialN(p : Polynomial<number>) : Polynomial<number> {
	const den	= real.commonDenominator(p.c.filter(()=>true));
	return p.map(v => Math.round(v * den));
}

export function integerPolynomial<T extends polyType & canop<'divmod'>>(p0 : Polynomial<T>|PolynomialN<T>, allowbig: false) : Polynomial<number>;
export function integerPolynomial<T extends polyType & canop<'divmod'>>(p0 : Polynomial<T>|PolynomialN<T>, allowbig?: true) : Polynomial<polyIType<T>>;

export function integerPolynomial<T extends polyType & canop<'divmod'>>(p0 : Polynomial<T>|PolynomialN<T>, allowbig = true) {
	const p = p0.unmonic();
	if (p.is(big.is)) {
		return allowbig ? p : p.map(v => Number(v));

	} else if (p.is(real.is)) {
		return integerPolynomialN(p);

	} else if (p.is(isInstanceMaker(rationalB))) {
		const p2: Polynomial<rationalB> = p;
		const m = big.lcm(...p2.c.filter(()=>true).map(v => v.den));
		return allowbig
			? p2.map(v => v.num * (m / v.den))
			: p2.map(v => Number(v.num * (m / v.den)));

	} else if (p.is(isInstanceMaker(rational))) {
		const p2: Polynomial<rational> = p;
		const m = integer.lcm(...p2.c.filter(()=>true).map(v => v.den as integer));
		return p2.map(v => v.num * (m / v.den));

	} else if (p.is(isScalar)) {
		const p2: Polynomial<scalar<any, any> & hasop<'recip'|'divmod'>> = p as any;
		const den = gen.commonDenominator(p2.c.filter(()=>true));
		const one = p2.leadCoeff().from(1);
		const bigpoly = p2.map(v => {
			const t = v.scale(den);
			t.divmod(one);
			return t;
		});
		return allowbig ? bigpoly : bigpoly.map(v => Number(v));
	} else {
		return undefined as any;
	}
}

export function polyEvaluate<T>(c: T[], x: T, monic?: boolean): T;
export function polyEvaluate<T, U extends evaluatable<T, U>>(c: T[], x: U, monic?: boolean): U;
export function polyEvaluate(c: any[], x: any, monic = false) {
	const xtype = typeof x;
	if (xtype === typeof c[0]) {
		switch (xtype) {
			case 'object':
				if (x.prototype === c[0].prototype)
					return sparseEvaluateT(c, x, monic);
				break;
			case 'number':
				return sparseEvaluate(c, x, monic);
			case 'bigint':
				return sparseEvaluateB(c, x);
		}
	}
	return sparseEvaluateTU(c, x, monic);
}

//-----------------------------------------------------------------------------
//	helpers
//-----------------------------------------------------------------------------

function insertSorted<T>(arr: T[], value: T, less: (a: T, b: T) => boolean = (a, b) => a < b): T[] {
	const i = arr.findIndex(x => less(value, x));
	if (i === -1)
		arr.push(value);
	else
   		arr.splice(i, 0, value);
	return arr;
}

function debugString(t: any, debug = false): string {
	if (!t)
		return '0';
	const s = debug && typeof t === 'object' && t && Symbol.for("debug.description") in t ? t[Symbol.for("debug.description")]() : String(t);
	return s.includes(' ') ? `(${s})` : s;
}

function coefficientString<T>(coef: T, i: number, x: string, debug: boolean): string {
	return (i ? `${coef === 1 ? '' : debugString(coef, debug)}${x}${i > 1 ? toSuperscript(i.toString()) : ''}` : `${debugString(coef, debug)}`);
}

function polynomialString<T>(coefficients: T[], x: string, debug: boolean): string {
	return  coefficients.map((coef: T, i) => coefficientString(coef, i, x, debug)).reverse().join(' + ');
}

function scalarPolynomialString<T extends hasop<'sign'|'neg'>>(coefficients: T[], x: string, debug: boolean): string {
	return coefficients.map((coef, i) => {
		const sign = coef.sign();
		return sign === 0 ? '' : (sign < 0 ? ' - ' : ' + ') + coefficientString(sign < 0 ? coef.neg() : coef, i, x, debug);
	}).reverse().join('');
}

//-----------------------------------------------------------------------------
//	sparse or dense arrays
//-----------------------------------------------------------------------------

function arrayCompare<T extends builtinNumber>(a: T[], b: T[]) {
	if (a.length < b.length)
		return -sign(b[b.length - 1]);
	if (a.length > b.length)
		return sign(a[a.length - 1]);
	for (let i = a.length; i--;) {
		const c = compare(a[i], b[i]);
		if (c)
			return c;
	}
	return 0;
}

function arrayCompareT<T extends hasop<'lt'|'sign'>>(a: T[], b: T[]) {
	if (a.length < b.length)
		return -b[b.length - 1].sign();
	if (a.length > b.length)
		return a[b.length - 1].sign();
	for (let i = a.length; i--;) {
		if (a[i] !== b[i]) {
			const c = a[i] && b[i] ? gen.compare(a[i], b[i]) : a[i] ? a[i].sign() : -b[i].sign();
			if (c)
				return c;
		}
	}
	return 0;
}

function arrayEq<T extends builtinNumber>(a: T[], b: T[]) {
	if (a.length !== b.length)
		return false;
	if (a.length === 0)
		return true;
	for (const i in a) {
		if (a[i] !== (b[i] ?? 0))
			return false;
	}
	for (const i in b) {
		if (b[i] && !a[i])
			return false;
	}
	return true;
}
function arrayEqT<T extends coeffOps<T>>(a: T[], b: T[]) {
	if (a.length !== b.length)
		return false;
	if (a.length === 0)
		return true;
	let haseq = false, hassign = false;
	for (const i in a) {
		const v = a[i];
		haseq	||= hasop('eq')(v);
		hassign ||= hasop('sign')(v);
		if (!b[i]) {
			if (!hassign || (v as any).sign())
				return false;
		} else if (!haseq || !(a[i] as any).eq(b[i])) {
			return false;
		}
	}
	for (const i in b) {
		hassign ||= hasop('sign')(b[i]);
		if (!a[i] && (!hassign || (b[i] as any).sign()))
			return false;
	}
	return true;
}
// scale & rscale

function arrayScale(a: number[], b: number): number[] {
	for (const i in a)
		a[i] *= b;
	return a;
}
function arrayScaleB(a: bigint[], b: bigint): bigint[] {
	for (const i in a)
		a[i] *= b;
	return a;
}
function arrayScaleT<T extends coeffOps<T>>(a: T[], b: T|number): T[] {
	if (typeof b === 'number') {
		for (const i in a)
			a[i] = a[i].scale(b);
	} else {
		for (const i in a)
			a[i] = a[i].mul(b);
	}
	return a;
}

function arrayRscaleB(a: bigint[], b: bigint): bigint[] {
	for (const i in a)
		a[i] /= b;
	return a;
}
function arrayRscaleT<T extends coeffOps<T>>(a: T[], b: T|number): T[] {
	if (typeof b === 'number')
		return arrayScaleT(a, 1 / b);
	for (const i in a)
		a[i] = a[i].div(b);
	return a;
}

//-----------------------------------------------------------------------------
//	sparse arrays
//-----------------------------------------------------------------------------
function sparseShift<T>(a: T[], n: number): T[] {
//	return n === 0 ? a : n > 0 ? Array(n).concat(a) as T[] : a.slice(-n);
	return n >= 0 ? Array(n).concat(a) as T[] : a.slice(-n);
}

// clean
/*
function sparseClean(a: number[]) {
	for (const i in a)
		if (a[i] === 0)
			delete a[i];
}
function sparseCleanB(a: bigint[]) {
	for (const i in a)
		if (a[i] === 0n)
			delete a[i];
}
function sparseCleanT<T extends coeffOps<T>>(a: T[]) {
	if (arrayOf(a, hasop('sign'))) {
		for (const i in a)
			if (a[i].sign() === 0)
				delete a[i];
	} else if (arrayOf(a, hasop('mag'))) {
		for (const i in a)
			if (lessThan(a[i].mag(), defaultEpsilon))
				delete a[i];
	}
}
*/
// trim

function sparseTrim(a: number[]) {
	const keys = Object.keys(a);
	let k = keys.length;
	while (k-- && a[+keys[k]] === 0)
		;
	a.length = k < 0 ? 0 : +keys[k] + 1;
}
function sparseTrimB(a: bigint[]) {
	const keys = Object.keys(a);
	let k = keys.length;
	while (k-- && a[+keys[k]] === 0n)
		;
	a.length = k < 0 ? 0 : +keys[k] + 1;
}

function sparseTrimT<T extends coeffOps<T>>(a: T[]) {
	const keys = Object.keys(a);
	let k = keys.length;
	if (k) {
		if (arrayOf(a, hasop('sign'))) {
			while (k-- && a[+keys[k]].sign() === 0)
				;
		} else {//if (arrayOf(a, hasop('mag'))) {
			claim(arrayOf(a, hasop('mag')));
			while (k-- && gen.approx0(a[+keys[k]], defaultEpsilon))
				;
		}
		a.length = k < 0 ? 0 : +keys[k] + 1;
	}
}

// add

function sparseAdd(a: number[], b: number[]): number[] {
	for (const i in b)
		a[i] = (a[i] ?? 0) + b[i];
	return a;
}
function sparseAddB(a: bigint[], b: bigint[]): bigint[] {
	for (const i in b)
		a[i] = (a[i] ?? 0n) + b[i];
	return a;
}
function sparseAddT<T extends coeffOps<T>>(a: T[], b: T[]): T[] {
	for (const i in b)
		a[i] = a[i] ? a[i].add(b[i]) : b[i];
	return a;
}

// sub

function sparseSub(a: number[], b: number[]): number[] {
	for (const i in b)
		a[i] = (a[i] ?? 0) - b[i];
	return a;
}
function sparseSubB(a: bigint[], b: bigint[]): bigint[] {
	for (const i in b)
		a[i] = (a[i] ?? 0n) - b[i];
	return a;
}

function sparseSubT<T extends coeffOps<T>>(a: T[], b: T[]): T[] {
	for (const i in b)
		a[i] = a[i] ? a[i].sub(b[i]) : b[i].neg();
	return a;
}

// evaluate

function sparseEvaluate(c: number[], x: number, monic: boolean): number {
	let result	= 0;
	let xpow	= 1;
	let exp 	= 0;
	
	for (const i in c) {
		for (const exp1 = +i; exp < exp1; ++exp)
			xpow *= x;
		result += c[i] * xpow;
	}
	if (monic) {
		for (const exp1 = c.length; exp < exp1; ++exp)
			xpow *= x;
		result += xpow;
	}
	return result;
}
function sparseEvaluateB(c: bigint[], x: bigint): bigint {
	let result	= 0n;
	let xpow	= 1n;
	let exp 	= 0;
	
	for (const i in c) {
		for (const exp1 = +i; exp < exp1; ++exp)
			xpow *= x;
		result += c[i] * xpow;
	}
	return result;
}
function sparseEvaluateT<T extends coeffOps<T>>(c: T[], x: T, monic: boolean): T {
	let result: T|undefined;
	let exp 	= 1;
	let xpow	= x;
	
	for (const i in c) {
		if (+i === 0) {
			result = c[0];
			continue;
		}
		for (const exp1 = +i; exp < exp1; ++exp)
			xpow = xpow.mul(x);
		result = result ? result.add(c[i].mul(xpow)) : c[i].mul(xpow);
	}
	if (monic) {
		for (const exp1 = c.length; exp < exp1; ++exp)
			xpow = xpow.mul(x);
		result = result ? result.add(xpow) : xpow;
	}
	return result ?? x.sub(x);
}
function sparseEvaluateTU<T, U extends evaluatable<T, U>>(c: T[], x: U, monic: boolean): U {
	let result: U|undefined;
	let xpow	= x;
	let exp 	= 1;
	
	for (const i in c) {
		const exp1 = +i;
		if (+i === 0) {
			result = x.from(c[exp1]);
			continue;
		}
		for (const exp1 = +i; exp < exp1; ++exp)
			xpow = xpow.mul(x);
		result = result ? result.add(xpow.scale(c[i])) : xpow.scale(c[i]);
	}
	if (monic) {
		for (const exp1 = c.length; exp < exp1; ++exp)
			xpow = xpow.mul(x);
		result = result ? result.add(xpow) : xpow;
	}
	return result ?? (hasop0('sub', x) ? x.sub(x) : undefined!);
}
// coefficients that only need scaling by a real x, e.g. vectors
function sparseEvaluateTS<T extends hasop<'add'|'scale', T>>(c: T[], x: number): T {
	let result: T|undefined;
	for (const i in c) {
		const term = c[i].scale(x ** +i);
		result = result ? result.add(term) : term;
	}
	return result!;
}

// multiply

function sparseMultiply(a: number[], b: number[], monic: boolean) {
	const r: number[] = [];
	for (const i in a) {
		const ai = a[i];
		for (const j in b) {
			const k = +i + +j;
			r[k] = (r[k] ?? 0) + ai * b[j];
		}
	}
	if (monic) {
		for (const i in a) {
			const k = +i + b.length;
			r[k] = (r[k] ?? 0) + a[i];
		}
		for (const i in b) {
			const k = +i + a.length;
			r[k] = (r[k] ?? 0) + b[i];
		}
	}
	return r;
}
function sparseMultiplyB(a: bigint[], b: bigint[]) {
	const r: bigint[] = [];
	for (const i in a) {
		const ai = a[i];
		for (const j in b) {
			const k = +i + +j;
			r[k] = (r[k] ?? 0n) + ai * b[j];
		}
	}
	return r;
}
function sparseMultiplyT<T extends coeffOps<T>>(a: T[], b: T[], monic: boolean) {
	const r: T[] = [];
	for (const i in a) {
		const ai = a[i];
		for (const j in b) {
			const k = +i + +j;
			r[k] = r[k] ? r[k].add(ai.mul(b[j])) : ai.mul(b[j]);
		}
	}
	if (monic) {
		for (const i in a) {
			const k = +i + b.length;
			r[k] = r[k] ? r[k].add(a[i]) : a[i];
		}
		for (const i in b) {
			const k = +i + a.length;
			r[k] = r[k] ? r[k].add(b[i]) : b[i];
		}
	}
	return r;
}

// divmod

function sparseDivMonic(a: number[], b: number[]) {
	const blen	= b.length;
	if (a.length >= blen) {
		for (let i = a.length - blen; i >= 0; --i) {
			const at = a[i + blen];
			if (at) {
				for (const j in b)
					a[i + +j] = (a[i + +j] ?? 0) - b[j] * at;
			}
		}
		return a.splice(blen);
	}
	return [];
}
function sparseDivMonicT<T extends coeffOps<T>>(a: T[], b: T[]) {
	const blen	= b.length;
	if (a.length >= blen) {
		for (let i = a.length - blen; i >= 0; --i) {
			const at = a[i + blen];
			if (at) {
				for (const j in b)
					a[i + +j] = a[i + +j] ? a[i + +j].sub(at.mul(b[j])) : at.mul(b[j]).neg();
			}
		}
		return a.splice(blen);
	}
	return [];
}
function sparseDivMod(a: number[], b: number[]) {
	const blen	= b.length - 1;
	if (a.length > blen) {
		const bt	= b[blen];
		for (let i = a.length - blen; i--;) {
			let at = a[i + blen];
			if (at) {
				at /= bt;
				for (const j in b)
					a[i + +j] = (a[i + +j] ?? 0) - b[j] * at;
				a[i + blen] = at;
			}
		}
		const q = a.splice(blen);
		sparseTrim(a);
		return q;
	}
	return [];
}
function sparseDivModB(a: bigint[], b: bigint[]) {
	const blen 	= b.length - 1;
	if (a.length > blen) {
		for (let i = a.length - blen; i--;) {
			const at = a[i + blen];
			if (at) {
				for (const j in b)
					a[i + +j] = (a[i + +j] ?? 0n) - b[j] * at;
				a[i + blen] = at;
			}
		}
		const q = a.splice(blen);
		sparseTrimB(a);
		return q;
	}
	return [];
}
function sparseDivModT<T extends coeffOps<T>>(a: T[], b: T[]) {
	const blen	= b.length - 1;
	if (a.length > blen) {
		const bt	= b[blen];
		for (let i = a.length - blen; i--;) {
			let at = a[i + blen];
			if (at) {
				at = at.div(bt);
				for (const j in b)
					a[i + +j] = a[i + +j] ? a[i + +j].sub(at.mul(b[j])) : at.mul(b[j]).neg();
				a[i + blen] = at;
			}
		}
		const q = a.splice(blen);
		sparseTrimT(a);
		return q;
	}
	return [];
}

// pseudo-division

function sparsePseudoDivmod(a: number[], b: number[]) {
	const blen	= b.length - 1;
	if (a.length > blen) {
		const bt = b[blen];
		for (let i = a.length - blen; i--;) {
			const at = a[i + blen];
			if (at) {
				arrayScale(a, bt);
				for (const j in b)
					a[i + +j] = (a[i + +j] ?? 0) - b[j] * at;
				a[i + blen] = at;
			}
		}
		const q = a.splice(blen);
		sparseTrim(a);
		return q;
	}
	return [];
}
function sparsePseudoDivmodB(a: bigint[], b: bigint[]) {
	const blen	= b.length - 1;
	if (a.length > blen) {
		const bt = b[blen];
		for (let i = a.length - blen; i--;) {
			const at = a[i + blen];
			if (at) {
				arrayScaleB(a, bt);
				for (const j in b)
					a[i + +j] = (a[i + +j] ?? 0n) - b[j] * at;
				a[i + blen] = at;
			}
		}
		const q = a.splice(blen);
		sparseTrimB(a);
		return q;
	}
	return [];
}
function sparsePseudoDivmodT<T extends coeffOps<T>>(a: T[], b: T[]) {
	const blen	= b.length - 1;
	if (a.length > blen) {
		const bt = b[blen];
		for (let i = a.length - blen; i--;) {
			const at = a[i + blen];
			if (at) {
				arrayScaleT(a, bt);
				for (const j in b)
					a[i + +j] = a[i + +j] ? a[i + +j].sub(at.mul(b[j])) : at.mul(b[j]).neg();
				a[i + blen] = at;
			}
		}
		const q = a.splice(blen);
		sparseTrimT(a);
		return q;
	}
	return [];
}

// synthetic-division

function sparseSyntheticDiv(a: number[], r: number): number {
	for (let i = a.length - 1; i--;)
		a[i] = (a[i] ?? 0) + a[i + 1] * r;
	return a.shift() ?? 0;
}
function sparseSyntheticDivR(a: number[], r: rational): number {
	for (let i = a.length - 1; i--;)
		a[i] = ((a[i] ?? 0) * r.den + a[i + 1] * r.num) / r.den;
	return a.shift() ?? 0;
}
function sparseSyntheticDivB(a: bigint[], r: bigint): bigint {
	for (let i = a.length - 1; i--;)
		a[i] = (a[i] ?? 0n) + a[i + 1] * r;
	return a.shift() ?? 0n;
}
function sparseSyntheticDivBR(a: bigint[], r: rationalB): bigint {
	let d = r.den;
	for (let i = a.length - 1; i--;) {
		a[i] = (a[i] ?? 0) * d + a[i + 1] * r.num;
		d *= r.den;
	}
	
	if (a[0] === 0n) {
		// if was a root, these divisions are safe
		for (let i = 0; i < a.length; i++) {
			d /= r.den;
			a[i] /= d;
		}
	} else {
		// otherwise scale up consistently
		d = r.den;
		for (let i = 1; i < a.length; i++) {
			a[i] *= d;
			d *= r.den;
		}
	}
	return a.shift() ?? 0n;
}
function sparseSyntheticDivT<T extends coeffOps<T>>(a: T[], r: T): T {
	for (let i = a.length - 1; i--;)
		a[i] = a[i] ? a[i].add(a[i + 1].mul(r)) : a[i + 1].mul(r);
	return a.shift()!;
}
function sparseSyntheticDivTR<T extends coeffOps<T>>(a: T[], r: rationalRoot<T>): T {
//	for (let i = a.length - 1; i--;)
//		a[i] = a[i] ? a[i].scale(r.den).add(a[i + 1].scale(r.num)) : a[i + 1].scale(r.num);
	const	den = r.den as number;
	let		d	= den;
	for (let i = a.length - 1; i--;) {
		a[i] = a[i] ? a[i].scale(d).add(a[i + 1].scale(r.num)) : a[i + 1].scale(r.num);
		d = d * den;
	}
	if (gen.approx0(a[0])) {
		// if was a root, these divisions are safe
		for (let i = 0; i < a.length; i++) {
			d /= den;
			a[i] = a[i].scale(1 / Number(d));
		}
	} else {
		// otherwise scale up consistently
		d = den;
		for (let i = 1; i < a.length; i++) {
			a[i] = a[i].scale(d);
			d *= den;
		}
	}
	return a.shift()!;
}


//-----------------------------------------------------------------------------
//	dense arrays
//-----------------------------------------------------------------------------
/*
// trim

function denseTrim(a: (number[])|(bigint[])) {
	while (a.length && !a[a.length - 1])
		a.pop();
}
function denseTrimT<T extends ops<T>>(a: T[]) {
	if (arrayOf(a, hasop('sign'))) {
		while (a.length && a[a.length - 1].sign() === 0)
			a.pop();
	} else {
		while (a.length && lessThan(a[a.length - 1].mag(), defaultEpsilon))
			a.pop();
	}
}

// add

function denseAdd(a: number[], b: number[]): number[] {
	for (const i in b)
		a[i] += b[i];
	return a;
}
function denseAddB(a: bigint[], b: bigint[]): bigint[] {
	for (const i in b)
		a[i] += b[i];
	return a;
}
function denseAddT<T extends ops<T>>(a: T[], b: T[]): T[] {
	for (const i in b)
		a[i] = a[i].add(b[i]);
	return a;
}

// sub

function denseSub(a: number[], b: number[]): number[] {
	for (const i in b)
		a[i] -= b[i];
	return a;
}
function denseSubB(a: bigint[], b: bigint[]): bigint[] {
	for (const i in b)
		a[i] -= b[i];
	return a;
}
function denseSubT<T extends ops<T>>(a: T[], b: T[]): T[] {
	for (const i in b)
		a[i] = a[i].sub(b[i]);
	return a;
}

// evaluate

function denseEvaluate(c: number[], t: number, monic: boolean): number {
	let i = c.length;
	let r = c[--i];
	if (monic)
		r += t;
	while (i--)
		r = r * t + c[i];
	return r;
}
function denseEvaluateB(c: bigint[], x: bigint): bigint {
	let i = c.length;
	let r = c[--i];
	while (i--)
		r = r * x + c[i];
	return r;
}
function denseEvaluateT<T extends ops<T>>(c: T[], t: T, monic: boolean): T {
	let i = c.length;
	let r = c[--i];
	if (monic)
		r = r.add(t);
	while (i--)
		r = r.mul(t).add(c[i]);
	return r;
}

function denseEvaluateNT<T extends ops<T> & hasop<'from'>>(c: number[], t: T, monic: boolean): T {
	let i = c.length;
	let r = t.from(c[--i]);
	if (monic)
		r = r.add(t);
	while (i--)
		r = r.mul(t).add(t.from(c[i]));
	return r;
}
function denseEvaluateBR(c: bigint[], x: rationalB): rationalB {
	let i = c.length;
	let acc		= c[--i];
	let denPow = 1n;
	while (i--) {
		denPow *= x.den;
		acc = acc * x.num + c[i] * denPow;
	}
	return new rationalB(acc, denPow);
}

// multiply

function denseMultiply(a: number[], b: number[], monic: boolean) {
	const r = new Array<number>(a.length + b.length).fill(0);
	for (let i = 0; i < a.length; i++)
		for (let j = 0; j < b.length; j++)
			r[i + j] += a[i] * b[j];

	if (monic) {
		for (let i = 0; i < a.length; i++)
			r[i + b.length] += a[i];

		for (let i = 0; i < b.length; i++)
			r[i + a.length] += b[i];
	}
}
function denseMultiplyB(a: bigint[], b: bigint[]) {
	const r = new Array<bigint>(a.length + b.length - 1).fill(0n);
	for (let i = 0; i < a.length; i++)
		for (let j = 0; j < b.length; j++)
			r[i + j] += a[i] * b[j];
	return r;
}
function denseMultiplyT<T extends ops<T>>(a: T[], b: T[], monic: boolean) {
	const zero = a[0].scale(0);
	const blen = monic ? b.length : b.length - 1;
	return Array.from({ length: a.length + blen }, (_, k) => {
		let sum = zero;
		for (let i = Math.max(0, k - blen); i <= Math.min(a.length - 1, k); i++)
			sum = sum.add(a[i].mul(b[k - i]));
		return sum;
	});
}

// divmod

function denseDivMod(a: number[], b: number[], monic: boolean) {
	const blen	= b.length - (monic ? 0 : 1);
	const qlen	= Math.max(a.length - b.length + 1, 0);
	const bt	= b[blen];
	const q: number[] = [];

	for (let i = qlen; i--;) {
		let at = a[i + blen];
		if (at) {
			if (!monic)
				at /= bt;
			q[i] = at;
			for (const j in b)
				a[i + +j] -= b[j] * at;
		} else {
			q[i] = 0;
		}
	}
	a.length = blen;
	denseTrim(a);
	return q;
}
function denseDivModB(a: bigint[], b: bigint[], monic: boolean) {
	const blen	= b.length - (monic ? 0 : 1);
	const qlen	= Math.max(a.length - b.length + 1, 0);
	const bt	= b[blen];
	const q: bigint[] = [];

	for (let i = qlen; i--;) {
		let at = a[i + blen];
		if (at) {
			if (!monic)
				at /= bt;
			q[i] = at;
			for (const j in b)
				a[i + +j] -= b[j] * at;
		} else {
			q[i] = 0n;
		}
	}
	a.length = blen;
	denseTrim(a);
	return q;
}
function denseDivModT<T extends ops<T>>(a: T[], b: T[], monic: boolean) {
	const blen	= b.length - (monic ? 0 : 1);
	const qlen	= Math.max(a.length - b.length + 1, 0);
	const bt	= b[blen];
	const q: T[] = [];

	for (let i = qlen; i--;) {
		let at = a[i + blen];
		if (at) {
			if (!monic)
				at = at.div(bt);
			q[i] = at;
			for (const j in b)
				a[i + +j] = a[i + +j].sub(b[j].mul(at));
		} else {
			q[i] = at;
		}
	}
	a.length = blen;
	denseTrimT(a);
	return q;
}


// pseudo-division

function densePseudoRem(a: number[], b: number[]) {
	const blen	= b.length - 1;
	const qlen	= Math.max(a.length - blen, 0);
	const bt	= b[blen];

	for (let i = qlen; i--;) {
		const at = a[i + blen];
		if (at) {
			arrayScale(a, bt);
			for (const j in b)
				a[i + +j] -= b[j] * at;
		}
	}
	a.length = blen;
	sparseTrim(a);
}
function densePseudoRemB(a: bigint[], b: bigint[]) {
	const blen	= b.length - 1;
	const qlen	= Math.max(a.length - blen, 0);
	const bt	= b[blen];

	for (let i = qlen; i--;) {
		const at = a[i + blen];
		if (at) {
			arrayScaleB(a, bt);
			for (const j in b)
				a[i + +j] -= b[j] * at;
		}
	}
	a.length = blen;
	sparseTrimB(a);
}
function densePseudoRemT<T extends ops<T>>(a: T[], b: T[]) {
	const blen	= b.length - 1;
	const qlen	= Math.max(a.length - blen, 0);
	const bt	= b[blen];

	for (let i = qlen; i--;) {
		const at = a[i + blen];
		if (at) {
			arrayScaleT(a, bt);
			for (const j in b)
				a[i + +j] = a[i + +j].sub(b[j].mul(at));
		}
	}
	a.length = blen;
	sparseTrimT(a);
}
*/
//-----------------------------------------------------------------------------
//	Polynomial with real coefficients
//-----------------------------------------------------------------------------

class polynomial implements Polynomial<number> {
	constructor(public c: number[]) {
		sparseTrim(c);
	}
	create(c: number[]): this {
		return new (this.constructor as any)(c);
	}

	is<U extends number>(g: (x: number) => x is U):	this is Polynomial<U>;
	is<U extends polyType>(g: (x: any) => x is U):	this is Polynomial<U>;
	is(g: (x: any) => boolean):						this is Polynomial<any> { return arrayOf(this.c, g as any); }

	leadCoeff() 				{ return this.c[this.c.length - 1] ?? 0; }
	unmonic()					{ return this; }
	degree()					{ return this.c.length - 1; }
	content() 					{ return real.gcd(...this.c); }
	shift(n: number)			{ return this.create(sparseShift(this.c, n)); }
	deriv() 					{ return this.create(this.c.slice(1).map((v, i) => v * (i + 1))); }

	dup()						{ return this.create(this.c.slice()); }
	abs()						{ return this.leadCoeff() < 0 ? this.create(this.c.map(v => -v)) : this; }
	neg()						{ return this.create(this.c.map(v => -v)); }
	sign()						{ return Math.sign(this.leadCoeff()); }
	from(x: number) 			{ return this.create([x]); }
	scale(b: number)			{ return this.create(this.c.map(a => a * b)); }
	rscale(b: number)			{ return this.scale(1 / b); }
	ipow(b: number)				{ return gen.ipow(this, b); }

	compare(b: polynomial)		{ return arrayCompare(this.c, b.c); }
	eq(b: polynomial)			{ return arrayEq(this.c, b.c); }
	lt(b: polynomial)			{ return this.compare(b) < 0; }
	add(b: number|polynomial) 	{ return this.dup().selfAdd(b); }
	sub(b: number|polynomial) 	{ return this.dup().selfSub(b); }
	mul(b: polynomial) 			{ return this.create(sparseMultiply(this.c, b.c, false)); }
	div(b: polynomial) 			{ return this.create(sparseDivMod(this.c.slice(), b.c)); }
	divmod(b: polynomial)		{ return this.create(sparseDivMod(this.c, b.c)); }
	pseudoDivmod(b: polynomial) { return this.create(sparsePseudoDivmod(this.c, b.c)); }

	syntheticDiv(b: number|rational): number {
		return typeof b === 'number'
			? sparseSyntheticDiv(this.c, b)
			: sparseSyntheticDivR(this.c, b);
	}

	evaluate<U extends evaluatable<number>|number>(t: U): U {
		return typeof t === 'number'
			? sparseEvaluate(this.c, t, false) as U
			: sparseEvaluateTU(this.c, t, false) as U;
	}

	selfAdd(b: number|polynomial) {
		if (b) {
			if (typeof b === 'number') {
				this.c[0] = (this.c[0] ?? 0) + b;
			} else {
				sparseAdd(this.c, b.c);
				sparseTrim(this.c);
			}
		}
		return this;
	}
	selfSub(b: number|polynomial) {
		if (b) {
			if (typeof b === 'number') {
				this.c[0] = (this.c[0] ?? 0) - b;
			} else {
				sparseSub(this.c, b.c);
				sparseTrim(this.c);
			}
		}
		return this;
	}
	selfScale(b: number) 		{ arrayScale(this.c, b); }
	selfRscale(b: number) 		{ this.selfScale(1 / b); }

	rationalRoots(): rational[] 					{ return rationalRoots(this); }
	realRoots(epsilon = defaultEpsilon): number[] 	{ return this.normalise().realRoots(epsilon); }
	allRoots(epsilon = defaultEpsilon): complex[] 	{ return this.normalise(epsilon).allRoots(epsilon); }

	normalise(epsilon = defaultEpsilon) {
		let i = this.c.length - 1;
		while (i && Math.abs(this.c[i]) < epsilon)
			i--;
		const f = 1 / this.c[i];
		return new polynomialN(this.c.slice(0, i).map(v => v * f));
	}

	map<U extends polyType>(func: (c: number, i: number) => U): Polynomial<U> {
		return Polynomial(sparseClean(this.c.map(func)));
	}

	toString(x = 'x', debug = false) {
		if (this.c.length < 2)
			return this.c.length ? String(this.c[0]) : '0';
		return coefficientString(this.leadCoeff(), this.degree(), x, debug) + this.c.slice(0, -1).map((coef, i) =>
			coef === 0 ? '' : (coef < 0 ? ' - ' : ' + ') + coefficientString(Math.abs(coef), i, x, debug)
		).reverse().join('');
	}
	[Symbol.for("debug.description")]() { return this.toString('x', true); }
}

//-----------------------------------------------------------------------------
//	Normalised (monic) Polynomial with implicit leading coefficient of 1
//-----------------------------------------------------------------------------

class polynomialN implements PolynomialN<number> {
	constructor(public c: number[]) {}
	is<U extends number>(g: (x: number) => x is U):	this is PolynomialN<U>;
	is<U extends polyType>(g: (x: any) => x is U):	this is PolynomialN<U>;
	is(g: (x: any) => boolean):						this is PolynomialN<any> { return arrayOf(this.c, g as any); }

	unmonic()				{ return new polynomial([...this.c, 1]); }
	degree()				{ return this.c.length; }
	deriv() 				{ return new polynomial([...this.c.slice(1).map((v, i) => v * (i + 1)), this.c.length]); }

	dup()					{ return new polynomialN(this.c.slice()); }
	abs()					{ return this; }
	sign()					{ return this.c.length ? 1 : 0; }
	mul(b: polynomialN) 	{ return new polynomialN(sparseMultiply(this.c, b.c, true)); }
	div(b: polynomialN) 	{ return new polynomialN(sparseDivMonic(this.c.slice(), b.c)); }

	evaluate<U extends number|evaluatable<number>>(t: U): U {
		return typeof t === 'number'
			? sparseEvaluate(this.c, t, true) as U
			: sparseEvaluateTU(this.c, t, true) as U;
	}
	rationalRoots(): rational[] 					{ return rationalRoots(this); }
	realRoots(epsilon = defaultEpsilon): number[] 	{ return normPolyRealRootsN(this.c, epsilon); }
	allRoots(epsilon = defaultEpsilon): complex[] 	{ return normPolyComplexRootsN(this.c, epsilon); }

	toString(x = 'x', debug = false) {
		return	this.degree() === 0 ? '1'
			:	coefficientString(1, this.degree(), x, debug) + this.c.map((coef, i) =>
					coef === 0 ? '' : (coef < 0 ? ' - ' : ' + ') + coefficientString(Math.abs(coef), i, x,debug)
			).reverse().join('');
	}
	[Symbol.for("debug.description")]() { return this.toString('x', true); }
}

//-----------------------------------------------------------------------------
//	Polynomial with bigint coefficients
//-----------------------------------------------------------------------------

class polynomialB implements Polynomial<bigint> {
	constructor(public c: bigint[]) {
		sparseTrimB(this.c);
	}
	create(c: bigint[]): this {
		return new (this.constructor as any)(c);
	}
	
	is<U extends bigint>(g: (x: bigint) => x is U):	this is Polynomial<U>;
	is<U extends polyType>(g: (x: any) => x is U):	this is Polynomial<U>;
	is(g: (x: any) => boolean):						this is Polynomial<any> { return arrayOf(this.c, g as any); }

	leadCoeff() 				{ return this.c[this.c.length - 1] ?? 0n; }
	unmonic()					{ return this; }
	degree()					{ return this.c.length - 1; }
	content()					{ return big.gcd(...this.c); }
	shift(n: number)			{ return new polynomialB(sparseShift(this.c, n)); }
	deriv() 					{ return this.create(this.c.slice(1).map((v, i) => v * BigInt(i + 1))); }

	dup()						{ return new polynomialB(this.c.slice()); }
	abs()						{ return this.leadCoeff() < 0n ? new polynomialB(this.c.map(v => -v)) : this; }
	neg()						{ return new polynomialB(this.c.map(v => -v)); }
	sign()						{ return big.sign(this.leadCoeff()); }
	from(x: bigint|number)		{ return new polynomialB([BigInt(x)]); }
	scale(b: bigint)			{ return new polynomialB(this.c.map(a => a * b)); }
	rscale(b: bigint)			{ return new polynomialB(this.c.map(a => a / b)); }
	ipow(b: number)				{ return gen.ipow(this, b); }

	compare(b: polynomialB)		{ return arrayCompare(this.c, b.c); }
	eq(b: polynomialB)			{ return arrayEq(this.c, b.c); }
	lt(b: polynomialB)			{ return this.compare(b) < 0; }
	add(b: bigint|polynomialB) 	{ return this.dup().selfAdd(b); }
	sub(b: bigint|polynomialB) 	{ return this.dup().selfSub(b); }
	mul(b: polynomialB) 		{ return new polynomialB(sparseMultiplyB(this.c, b.c)); }
	div(b: polynomialB) 		{ return new polynomialB(sparseDivModB(this.c.slice(), b.c)); }
	divmod(b: polynomialB) 		{ return new polynomialB(sparseDivModB(this.c, b.c)); }
	pseudoDivmod(b: polynomialB)	{ return new polynomialB(sparsePseudoDivmodB(this.c, b.c)); }

	syntheticDiv(b: bigint|rationalB): bigint {
		return typeof b === 'bigint'
			? sparseSyntheticDivB(this.c, b)
			: sparseSyntheticDivBR(this.c, b);
	}

	evaluate<U extends bigint|rationalB>(t: U): U {
		return (typeof t === 'bigint'
			? sparseEvaluateB(this.c, t)
			: rationalB(sparseEvaluateB(this.c, t.num), sparseEvaluateB(this.c, t.den))
		 ) as U;
	}

	selfAdd(b: bigint|polynomialB) {
		if (b) {
			if (typeof b === 'bigint') {
				this.c[0] = (this.c[0] ?? 0n) + b;
			} else {
				sparseAddB(this.c, b.c);
				sparseTrimB(this.c);
			}
		}
		return this;
	}
	selfSub(b: bigint|polynomialB) {
		if (b) {
			if (typeof b === 'bigint') {
				this.c[0] = (this.c[0] ?? 0n) - b;
			} else {
				sparseSubB(this.c, b.c);
				sparseTrimB(this.c);
			}
		}
		return this;
	}
	selfScale(b: bigint) 	{ arrayScaleB(this.c, b); }
	selfRscale(b: bigint) 	{ arrayRscaleB(this.c, b); }

	rationalRoots(): rationalB[]	{ return rationalRoots(this); }
	allRoots(): never				{ return undefined as never; }

	realRoots(): rationalB[] {
		const sf = squareFreeFactorization(this);
		const roots: rationalB[] = [];

		for (const {factor, multiplicity} of sf) {
			roots.push(...Array(multiplicity).fill(squareFreeRationalRootsB(factor as Polynomial<bigint>)).flat());
			if (factor.degree() > 0)
				roots.push(...factor.normalise().realRoots());
		}
		return roots;
	}

	normalise(_epsilon = defaultEpsilon) {
		const d = this.leadCoeff();
		return new polynomialNT<rationalB>(this.c.slice(0, -1).map(v => rationalB(v, d)));
	}
	map<U extends polyType>(func: (c: bigint, i: number) => U): Polynomial<U> {
		return Polynomial(sparseClean(this.c.map(func)));
	}

	toString(x = 'x', debug = false) {
		return this.c.map((coef, i) => {
			return i === this.degree() ? coefficientString(coef, i, x, debug)
				:  (coef < 0n ? ' - ' : ' + ') + coefficientString(big.abs(coef), i, x, debug);
		}).reverse().join('');
	}
	[Symbol.for("debug.description")]() { return this.toString('x', true); }
}

//-----------------------------------------------------------------------------
//	Polynomial with generic coefficients supporting ops interface
//-----------------------------------------------------------------------------

class polynomialT<T extends coeffOps<T>> implements Polynomial<T> {
	constructor(public c: T[]) {
		sparseTrimT(c);
	}
	create(c: T[]): this {
		return new (this.constructor as any)(c);
	}
	is<U extends T>(g: (x: T) => x is U):			this is Polynomial<U>;
	is<U extends polyType>(g: (x: any) => x is U):	this is Polynomial<U>;
	is(g: (x: any) => boolean):						this is Polynomial<any> { return this.c.length ? g(this.leadCoeff()) : false; }

	isCoeff(b: any): b is T	{ return b.constructor === this.leadCoeff()?.constructor; }

	unmonic()						{ return this; }
	leadCoeff() 					{ return this.c[this.c.length - 1]; }
	degree()						{ return this.c.length - 1; }
	content()						{ return gen.gcd(...this.c as any); }
	shift(n: number)				{ return this.create(sparseShift(this.c, n)); }
	deriv() 						{ return this.create(this.c.slice(1).map((v, i) => v.scale(i + 1))); }

	dup() 							{ return this.create(this.c.slice()); }
	abs()							{ return this.is(hasop('sign')) && this.c[this.c.length-1].sign() < 0 ? this.create(this.c.map(v => v.neg())) : this; }
	neg()							{ return this.create(this.c.map(v => v.neg())); }
	sign()							{ return this.c.length < 1 ? 0 : this.is(hasop('sign')) ? this.c[this.c.length-1].sign() : NaN; }
	scale(b: number|T)				{ return this.create(typeof b === 'number' ? this.c.map(a => a.scale(b)) : this.c.map(a => a.mul(b))); }
	rscale(b: number|T)				{ return typeof b === 'number' ? this.scale(1 / b) : this.create(this.c.map(a => a.div(b))); }
	ipow(b: number)					{ return gen.ipow(this, b); }

	compare(b: polynomialT<T>)		{ return this.is(hasop('lt')) ? arrayCompareT(this.c as any, b.c as any) : NaN; }
	eq(b: polynomialT<T>) 			{ return arrayEqT(this.c, b.c); }
	lt(b: polynomialT<T>)			{ return this.compare(b) < 0; }
	add(b: T|polynomialT<T>) 		{ return this.dup().selfAdd(b); }
	sub(b: T|polynomialT<T>) 		{ return this.dup().selfSub(b); }
	mul(b: polynomialT<T>) 			{ return this.create(sparseMultiplyT(this.c, b.c, false)); }
	div(b: polynomialT<T>) 			{ return this.dup().divmod(b); }
	divmod(b: polynomialT<T>) 		{ return this.create(sparseDivModT(this.c, b.c)); }
	pseudoDivmod(b: polynomialT<T>) { return this.create(sparsePseudoDivmodT(this.c, b.c)); }

	syntheticDiv(b: T|rationalRoot<T>): T {
		return this.isCoeff(b)
			? sparseSyntheticDivT(this.c, b)
			: sparseSyntheticDivTR(this.c, b);
	}

	from(x: number|T) {
		if (!real.is(x))
			return this.create([x]);
		const lead = this.leadCoeff();
		if (lead && hasop('from')(lead))
			return this.create([lead.from(x)]);
		throw new Error("Cannot create polynomial from type");
	}

	evaluate(t: any) {
		return typeof t === 'number' ? sparseEvaluateTS(this.c, t)
			: this.isCoeff(t) ? sparseEvaluateT(this.c, t, false)
			: sparseEvaluateTU(this.c, t, false);
	}

	selfAdd(b: T|polynomialT<T>) {
		if (b) {
			if (b instanceof polynomialT) {
				sparseAddT(this.c, b.c);
				sparseTrimT(this.c);
			} else {
				this.c[0] = this.c[0] ? this.c[0].add(b) : b;
			}
		}
		return this;
	}
	selfSub(b: T|polynomialT<T>) {
		if (b) {
			if (b instanceof polynomialT) {
				sparseSubT(this.c, b.c);
				sparseTrimT(this.c);
			} else {
				this.c[0] = this.c[0] ? this.c[0].sub(b) : b.neg();
			}
		}
		return this;
	}
	selfScale(b: number|T) 			{ arrayScaleT(this.c, b); }
	selfRscale(b: number|T) 		{ arrayRscaleT(this.c, b); }

	rationalRoots(): rationalRoot<T>[] 					{ return rationalRoots(this); }
	realRoots(epsilon = defaultEpsilon): realRoot<T>[] 	{ return this.normalise().realRoots(epsilon) as any; }
	allRoots(epsilon = defaultEpsilon): complexFor<T>[] { return this.normalise().allRoots!(epsilon) as any; }

	normalise(epsilon = defaultEpsilon): PolynomialN<normalized<T>> {
		let i = this.c.length - 1;
		if (this.is(hasop('mag'))) {
			while (i && gen.approx0(this.c[i], epsilon))
				i--;
		} else {
			claim(this.is(hasop('sign')));
			while (i && this.c[i].sign() === 0)
				i--;
		}

		const f = this.c[i];
		return new polynomialNT<T>(this.c.slice(0, i).map(v => v.div(f))) as unknown as PolynomialN<normalized<T>>;
	}

	map<U extends polyType>(func: (c: T, i: number) => U): Polynomial<U> {
		return Polynomial(sparseClean(this.c.map(func)));
	}

	toString(x = 'x', debug = false) {
		if (this.c.length < 2)
			return this.c.length ? String(this.c[0]) : '0';
		const c = this.c.slice(0, -1);
		const s = coefficientString(this.leadCoeff(), c.length, x, debug);
		if (arrayOf(c, hasop('sign')))
			return s + scalarPolynomialString(c as any, x, debug);
		const s2 = polynomialString(c, x, debug);
		return s2 ? s + ' + ' + s2 : s;
	}
//	[Symbol.for("debug.description")]() { return this.toString('x', true); }
}

//-----------------------------------------------------------------------------
//	Normalised (monic) General Polynomial with implicit leading coefficient of 1
//-----------------------------------------------------------------------------

class polynomialNT<T extends coeffOps<T>> implements PolynomialN<T> {
	constructor(public c: T[]) {}
	is<U extends T>(g: (x: T) => x is U):			this is PolynomialN<U>;
	is<U extends polyType>(g: (x: any) => x is U):	this is PolynomialN<U>;
	is(g: (x: any) => boolean):						this is PolynomialN<any> { return arrayOf(this.c, g as any); }

	isCoeff(b: any): b is T	{ return arrayOf(this.c, (x: any): x is T => x.constructor === b.constructor); }

	unmonic()	{
		const x = arrayEntry(this.c);
		if (!x || !hasop('from')(x))
			throw new Error("can't unmonic");
		return new polynomialT([...this.c, x.from(1)]);
	}
	degree()	{ return this.c.length; }
	deriv()		{
		if (hasop('from')(this.c[0]))
			return new polynomialT<T>([...this.c.slice(1).map((v, i) => v.scale(i + 1)), this.c[0].from(this.c.length)]);
		return undefined as never;
	}

	dup()					{ return new polynomialNT<T>(this.c.slice()); }
	abs()					{ return this; }
	sign()					{ return this.c.length ? 1 : 0; }
	mul(b: PolynomialN<T>)	{ return new polynomialNT<T>(sparseMultiplyT(this.c, b.c, true)); }
	div(b: polynomialNT<T>) { return new polynomialNT<T>(sparseDivMonicT(this.c.slice(), b.c)); }

	evaluate(t: any) {
		return this.isCoeff(t)
			? sparseEvaluateT(this.c, t, true)
			: sparseEvaluateTU(this.c, t, true);
	}

	rationalRoots(): rationalRoot<T>[] {
		return rationalRoots(this);
	}
	realRoots(epsilon = defaultEpsilon): realRoot<T>[] {
		if (this.is(isScalar)) {
			const eps = this.c[0].from(epsilon);
			return (this.is(hasop('rpow'))
				? normPolyRealRootsT(this.c, eps)
				: refine_roots(this, sturmIsolateIntervalsT(this, eps).map(i => bisectRootT(this, i.min, i.max, eps)))
		 	) as any;
		}
		return undefined as never;
	}
	allRoots(epsilon = defaultEpsilon): complexFor<T>[] {
		if (this.is(isScalarExt))
			return normPolyComplexRootsT(this.c, this.c[0].from(epsilon)) as complexFor<T>[];
		return undefined as never;
	}

	toString(x = 'x', debug = false) {
		if (this.degree() === 0)
			return '1';
		const s = coefficientString(1, this.degree(), x, debug);
		if (arrayOf(this.c, hasop('sign')))
			return s + scalarPolynomialString(this.c as any, x, debug);
		const s2 = polynomialString(this.c, x, debug);
		return s2 ? s + ' + ' + s2 : s;
	}
	[Symbol.for("debug.description")]() { return this.toString('x', true); }
}

//-----------------------------------------------------------------------------
//	Factorization Helpers
//-----------------------------------------------------------------------------

// modifies p to hold remainder (should be 0)
export function changeOfBasis<T extends polyType>(p: Polynomial<T>, g: Polynomial<T>): Polynomial<T> {
	const deg_g = g.degree();
	const max_k = Math.floor(p.degree() / Math.max(1, deg_g));
	const q: T[] = [];

	for (let k = 0, pow = g.from(1); p.degree() >= k * deg_g && k <= max_k; ++k, pow = pow.mul(g)) {
		const qk	= p.div(pow);
		// The constant term of qk is the coefficient for g(x)^k
		if (qk.c[0]) {
			q[k] = qk.c[0];
			p.selfSub(pow.scale(q[k]));		// Subtract qk * pow from r
		}
	}
	return Polynomial(q);
}

export function changeOfBasisPower<T extends polyType>(p: Polynomial<T>, g: number): Polynomial<T> {
	const q: T[] = [];
	if (g > 0) {
		const max_k = Math.floor(p.degree() / g);
		for (let k = 0; k <= max_k; ++k) {
			const c = p.c[k * g];
			if (c)
				q[k] = c;
		}
	} else {
		for (const k in p.c)
			q[+k * -g] = p.c[k];
	}
	return Polynomial(q);
}

export function powers<T extends polyType & canop<'sign'>>(a: Polynomial<T>|PolynomialN<T>) {
	const c = a.c;
	const filt: (i: integer)=>boolean = arrayOf(c, real.is) ? i => c[i] != 0 : i => (c[i] as any).sign() !== 0; 
	const keys = Object.keys(a.c).map(i => +i as integer).filter(filt);
	if (!('leadCoeff' in a))
		keys.push(a.degree() as integer);
	return keys;
}


function gcdPowers(c: number[], monic: boolean) {
	return c.length < 2 || c[1] ? 1 : integer.gcd(...Object.keys(c).map(i => +i as integer).filter(i => c[i] !== 0), ...(monic ? [c.length as integer] : []) );
}
function gcdPowersT<T extends hasop<'sign'>>(c: T[], monic: boolean) {
	return c.length < 2 || c[1].sign() ? 1 : integer.gcd(...Object.keys(c).map(i => +i as integer).filter(i => c[i].sign() !== 0), ...(monic ? [c.length as integer] : []) );
}
function onlyPowers<T>(c: T[], gcd: number) {
	return Array.from({length: c.length / gcd}, (_, i) => c[i * gcd]);
}

export function polyGCD<T extends polyType>(a: Polynomial<T>, b: Polynomial<T>) {
	a = a.dup();
	b = b.dup();

	while (b.degree() >= 0) {	
		a.pseudoDivmod(b);
		const cont = a.content();
		if (cont)
			a.selfRscale(cont);

		[a, b] = [b, a];
	}
	return a;
}

// Polynomial Remainder Sequence
export function PRS<T extends polyType>(a: Polynomial<T>, b: Polynomial<T>) {
	a = a.dup();
	b = b.dup();
	const seq = [a.dup()];

	while (b.degree() >= 0 && seq.length < 128) {	
		seq.push(b.dup());
		a.pseudoDivmod(b);

		if (a.degree() > 0) {
			const cont = a.content();
			if (cont)
				a.selfRscale(cont);
		}

		[a, b] = [b, a];
	}
	return seq;
}

export function squareFreeFactorization<T extends polyType>(f: Polynomial<T>|PolynomialN<T>): Factor<T>[] {
	const res: Factor<T>[] = [];

	if (f.degree() <= 0)
		return [{factor: f.unmonic(), multiplicity: 1}];

	let a = f.unmonic().dup();

	let minDeg = 0;
	for (const i in a.c) {
		if (!gen.approx0(a.c[i])) {
			minDeg = +i;
			break;
		}
	}
	if (minDeg > 0) {
		claim(a.is(canop('from')));
		res.push({ factor: a.create([gen.from(a.leadCoeff(), 1)]).shift(1) as Polynomial<T>, multiplicity: minDeg });
		a = a.shift(-minDeg);
	}

	const a0	= a.dup();
	let b		= a.deriv();
	while (b.degree() >= 0) {	
		a.pseudoDivmod(b);
		const cont = a.content();
		if (cont)
			a.selfRscale(cont);
		[a, b] = [b, a];
	}

	if (a.degree() === 0) {
		res.push({ factor: a0, multiplicity: 1 });
		return res;
	}

	b = a;
	a = a0.pseudoDivmod(b);

	let scale : T | undefined;

	for (let multiplicity = 1; multiplicity < 256 && a.degree() > 0; multiplicity++) {
		const a0 = a.dup();
		const b0 = b.dup();

		while (b.degree() >= 0) {	
			a.pseudoDivmod(b);
			const cont = a.content();
			if (cont)
				a.selfRscale(cont);
			[a, b] = [b, a];
		}
		
		const factor	= a0.pseudoDivmod(a);
		
		if (factor.degree() > 0) {
			const cont = factor.content();
			if (cont) {
				factor.selfRscale(cont);
				scale = scale ? gen.mul(scale, cont) : cont;
			}
			res.push({ factor, multiplicity });
		}

		b = b0.pseudoDivmod(a);
	}

	if (scale)
		res[0].factor.selfScale(scale);
	return res;
}


//-----------------------------------------------------------------------------
//	lagrange root bounds
//-----------------------------------------------------------------------------

function sumTop2(a: number[]) {
	if (a.length < 2)
		return a.length === 1 ? a[0] : 0;
	let max1 = -Infinity, max2 = -Infinity;
	for (const v of a) {
		if (v > max1) {
			max2 = max1;
			max1 = v;
		} else if (v > max2) {
			max2 = v;
		}
	}
	return max1 + max2;
}

function sumTop2T<T extends hasop<'add'|'lt', T>>(a: T[]) : T | undefined {
	if (a.length < 2)
		return a[0];
	let max1 = a[0], max2 = a[0];
	for (const v of a) {
		if (max1.lt(v)) {
			max2 = max1;
			max1 = v;
		} else if (max2.lt(v)) {
			max2 = v;
		}
	}
	return max1.add(max2);
}

function getMags<T extends polyType & (canop<'mag'>|canop<'abs'>)>(k: PolynomialN<T>) : (number | hasop<'valueOf'> | hasop<'rpow'|'add'|'lt'>)[] {
	return	k.is(real.is)		? k.c.map(c => Math.abs(c as number))
		:	k.is(hasop('mag'))	? k.c.map(c => c.mag()) as any
		:	k.is(hasop('abs'))	? k.c.map(c => c.abs())
		:	k.c as any;
}

function getTerms<T extends polyType & (canop<'mag'>|canop<'abs'>)>(k: PolynomialN<T>) {
	const mags	= getMags(k);
	const N		= k.degree();
	return  arrayOf(mags, hasop('rpow'))
		? mags.map((c, i) => c.rpow(1, (N - i)))
		: mags.map((c, i) => Math.pow(Number(c), 1 / (N - i)));
}


function complexBound<T extends polyType & (canop<'mag'>|canop<'abs'>)>(k: PolynomialN<T>) {
	const terms	= getTerms(k);
	return arrayOf(terms, real.is) ? sumTop2(terms) : sumTop2T(terms);
}

function realBoundN(k: PolynomialN<number>): real.extent {
	const N = k.c.length;
	const terms = k.c.map((c, i) => Math.pow(Math.abs(c), 1 / (N - i)));

	return new real.extent(
		-sumTop2(terms.filter((x, i) => (i % 2 == 0) === (k.c[i] > 0))),
		sumTop2(terms.filter((x, i) => k.c[i] < 0))
	);
}

function realBoundT<T extends scalar<T> & hasop<'rpow'>>(k: PolynomialN<T>) : gen.extent<T>;
function realBoundT<T extends scalar<T>>(k: PolynomialN<T>) : real.extent;
function realBoundT<T extends scalar<T>>(k: PolynomialN<T>) {
	const terms	= getTerms(k);
	if (arrayOf(terms, real.is)) {
		return new real.extent(
			-sumTop2(terms.filter((x, i) => (i % 2 == 0) === (k.c[i].sign() > 0))),
			sumTop2(terms.filter((x, i) => k.c[i].sign() < 0))
		);
	} else {
		return new gen.extent(
			sumTop2T(terms.filter((x, i) => (i % 2 == 0) === (k.c[i].sign() > 0))).neg(),
			sumTop2T(terms.filter((x, i) => k.c[i].sign() < 0))
		);
	}
}

//-----------------------------------------------------------------------------
//	root refinement
//-----------------------------------------------------------------------------

function bisectRootN(p: Polynomial<number> | PolynomialN<number>, min: number, max: number, threshold: number, maxIter = 10) {
	let fmin = p.evaluate(min);

	for (let i = 0; i < maxIter && max - min > threshold; i++) {
		const mid	= 0.5 * (min + max);
		const fmid	= p.evaluate(mid);
		// choose side where sign changes
		if (fmin * fmid <= 0) {
			max		= mid;
		} else {
			min		= mid;
			fmin	= fmid;
		}
	}
	return 0.5 * (min + max);
}
function bisectRootT<T extends scalar<T>>(p: Polynomial<T> | PolynomialN<T>, min: T, max: T, threshold: T, maxIter = 10) {
	let fmin = p.evaluate(min);

	for (let i = 0; i < maxIter && threshold.lt(max.sub(min)); i++) {
		const mid	= min.add(max).scale(0.5);
		const fmid	= p.evaluate(mid);
		// choose side where sign changes
		if (fmin.sign() != fmid.sign()) {
			max		= mid;
		} else {
			min		= mid;
			fmin	= fmid;
		}
	}
	return min.add(max).scale(0.5);
}

function halleyN(p: Polynomial<number> | PolynomialN<number>, d1: Polynomial<number>, d2: Polynomial<number>, x: number, maxIter = 10, epsilon = 1e-14) {
	for (let i = 0; i < maxIter; i++) {
		const f		= p.evaluate(x);
		const f1	= d1.evaluate(x);
		const f2	= d2.evaluate(x);
		const denom = 2 * f1 * f1 - f * f2;
		if (denom === 0)
			break;
		const dx = (2 * f * f1) / denom;
		x -= dx;
		if (Math.abs(dx) < epsilon * Math.max(1, Math.abs(x)))
			break;
	}
	return x;
}
function halleyScalarT<T extends coeffOps<T> & hasop<'sign'|'abs'>>(p: Polynomial<T> | PolynomialN<T>, d1: Polynomial<T>, d2: Polynomial<T>, x: T, maxIter = 10, threshold?: T) {
	for (let i = 0; i < maxIter; i++) {
		const f		= p.evaluate(x);
		const f1	= d1.evaluate(x);
		const f2	= d2.evaluate(x);
		const denom = f1.mul(f1).scale(2).sub(f.mul(f2));
		if (denom.sign() === 0)
			break;
		const dx = f.mul(f1).scale(2).div(denom);
		x = x.sub(dx);

		if (threshold && dx.abs().lt(threshold))
			break;
	}
	return x;
}

function halleyT<T extends coeffOps<T>>(p: Polynomial<T> | PolynomialN<T>, d1:Polynomial<T>, d2:Polynomial<T>, x: T, maxIter = 10) {
	for (let i = 0; i < maxIter; i++) {
		const f		= p.evaluate(x);
		const f1	= d1.evaluate(x);
		const f2	= d2.evaluate(x);
		const denom = f1.mul(f1).scale(2).sub(f.mul(f2));
		const dx	= f.mul(f1).scale(2).div(denom);
		x = x.sub(dx);
	}
	return x;
}

export function refine_roots<T extends polyType>(P: Polynomial<T> | PolynomialN<T>, x: realRoot<T>[], count = 1): realRoot<T>[] {
	if (P.degree() < 2)
		return x;

	const	d1	= P.deriv();
	const	d2	= d1.deriv();

	const halley = arrayOf(P.c, real.is) ? halleyN : arrayOf(P.c as any, isScalar) ? halleyScalarT : halleyT;
	return x.map(x => halley(P as any, d1 as any, d2 as any, x as any, count)) as any;
}

//-----------------------------------------------------------------------------
//	Bernstein form on [0, 1]
//-----------------------------------------------------------------------------

/** The Bernstein coefficients on [0, 1] of p (or of power coefficients, lowest first): p(t) = Σ b_k C(n,k) tᵏ (1-t)ⁿ⁻ᵏ. Over [0, 1]
 *  p lies between the least and greatest of them, and has at most as many roots in (0, 1) as they change sign (and an even number fewer) */
export function bernstein(p: Polynomial<number> | number[]): number[] {
	const	a	= Array.isArray(p) ? p : p.c, n = a.length - 1;
	// b_k = Σ_{i≤k} C(k,i) / C(n,i) a_i
	return a.map((_, k) => {
		let	s = 0, ck = 1, cn = 1;
		for (let i = 0; i <= k; i++) {
			s	+= ck / cn * a[i];
			ck	= ck * (k - i) / (i + 1);
			cn	= cn * (n - i) / (i + 1);
		}
		return s;
	});
}

/** The real roots of p in [0, 1], sorted. Its Bernstein coefficients are halved (de Casteljau) until each piece's change sign at most
 *  once; a piece whose change once holds one root, found by Newton kept within it on the piece's own coefficients. A root of even
 *  multiplicity, which no piece brackets, is where halving reaches 1e-15. A tiny leading coefficient needs no special care */
export function unitIntervalRoots(p: Polynomial<number> | number[]): number[] {
	const	a	= Array.isArray(p) ? p : p.c;
	let		n	= a.length - 1;
	while (n >= 0 && a[n] === 0)
		n--;
	if (n < 1)
		return [];

	const	roots: number[] = [];
	const	add	= (t: number) => { if (!roots.length || t - roots[roots.length - 1] > 1e-15) roots.push(t); };
	const	b	= bernstein(a.slice(0, n + 1));
	if (b[0] === 0)
		roots.push(0);
	piece(b, 0, 1, 0);
	if (b[n] === 0)
		add(1);
	return roots;

	function changes(b: number[]) {
		let	v = 0, s = 0;
		for (const k of b) {
			if (k) {
				if (s && (k > 0) !== (s > 0))
					v++;
				s = k;
			}
		}
		return v;
	}

	function piece(b: number[], t0: number, t1: number, depth: number) {
		const	v	= changes(b);
		if (v === 0)
			return;
		if (v === 1 && b[0] && b[n])
			return add(solve(b, t0, t1));

		const	tm	= (t0 + t1) / 2;
		if (depth >= 50)
			return add(tm);
		// halved at ½: the left piece's coefficients are the first of each level, the right's the last
		const	l = b.slice(), r = b.slice(), w = b.slice();
		for (let j = 0; j <= n; j++) {
			l[j]		= w[0];
			r[n - j]	= w[n - j];
			for (let i = 0; i < n - j; i++)
				w[i] = (w[i] + w[i + 1]) / 2;
		}
		piece(l, t0, tm, depth + 1);
		if (l[n] === 0)
			add(tm);
		piece(r, tm, t1, depth + 1);
	}

	// the one root in a piece whose ends differ in sign, in u over the piece, Newton falling back on halving where it leaves the bracket
	function solve(b: number[], t0: number, t1: number) {
		const	w = b.slice(), width = t1 - t0, rising = b[0] < 0;
		let		lo = 0, hi = 1, u = 0.5;
		for (let k = 0; k < 64; k++) {
			for (let i = 0; i <= n; i++)
				w[i] = b[i];
			for (let j = n; j > 1; j--)
				for (let i = 0; i < j; i++)
					w[i] += u * (w[i + 1] - w[i]);
			const	f = w[0] + u * (w[1] - w[0]), df = n * (w[1] - w[0]);
			if (f === 0)
				break;
			if ((f < 0) === rising)
				lo = u;
			else
				hi = u;
			let		next = u - f / df;
			if (!(next > lo && next < hi))
				next = (lo + hi) / 2;
			const	step = Math.abs(next - u) * width;
			u = next;
			if (step <= 2.3e-16 * Math.abs(t0 + u * width) || (hi - lo) * width <= 1e-300)
				break;
		}
		return t0 + u * width;
	}
}

//-----------------------------------------------------------------------------
//	real roots
//-----------------------------------------------------------------------------

// the roots of the monic cubic x³ + k2 x² + k1 x + k0 by Cardano's formula (trigonometric where all three are real)
function cubicFormula(k: number[]): number[] {
	const	e	= k[2] / 3;
	const	f	= e * e - k[1] / 3;
	const	g	= (e * k[1] - k[0]) / 2 - e * e * e;
	const	h	= g * g - f * f * f;

	if (h < 0) {
		//3 real roots
		const	angle	= Math.atan2(real.copySign(Math.sqrt(-h), g), g) / 3;
		const	c		= Math.cos(angle), s = Math.sin(angle);
		const	rf		= Math.sqrt(f);
		return [
			2 * rf * c - e,
			-rf * (c + sqrt3 * s) - e,
			-rf * (c - sqrt3 * s) - e,
		].sort((a, b) => a - b);

	} else if (h > 0) {
		//1 real root, 2 imaginary (y + iz) & (y - iz)
		const	rh = Math.sqrt(h);
		const	x = Math.cbrt(g + rh);
		const	y = Math.cbrt(g - rh);
		return [x + y - e, /*-0.5 * (x + y) - e,	sqrt3 / 2 * (x - y)*/];
	} else {
		// a double root and another, or (f = 0) all three equal
		return f ? [2 * g / f - e, -g / f - e].sort((a, b) => a - b) : [-e];
	}
}

// the real roots of the monic quartic x⁴ + k3 x³ + k2 x² + k1 x + k0 by Ferrari's method
function quarticFormula(k: number[], epsilon: number): number[] {
	//  substitute x = y - A/4 to eliminate cubic term:
	//	x^4 + px^2 + qx + r = 0
	const a2	= k[3] * k[3];
	const p		= k[2] - 3 * a2 / 8;
	const q		= a2 * k[3] / 8 - k[3] * k[2] / 2 + k[1];
	const t		= -3 * a2 * a2 / 256 + a2 * k[2] / 16 - k[3] * k[1] / 4 + k[0];

	let roots3;
	if (Math.abs(t) < epsilon) {
		// no absolute term: y(y^3 + py + q) = 0
		roots3 = [0, ...normPolyRealRootsN([q, p, 0], epsilon)];
	} else {
		// solve the resolvent cubic ...
		const r 	= normPolyRealRootsN([-q * q / 8, p * p / 4 - t, p], epsilon);
		// its largest root polished: where that is tiny beside p, the cubic's formula loses it to cancellation
		let		m	= Math.max(...r);
		for (let i = 0; i < 3; i++) {
			const	f = ((m + p) * m + p * p / 4 - t) * m - q * q / 8, df = (3 * m + 2 * p) * m + p * p / 4 - t;
			if (df)
				m -= f / df;
		}
		const v 	= Math.sqrt(m * 2);
		const u 	= m > 0 ? q / Math.sqrt(m * 8) : 0;
		roots3 = [...normPolyRealRootsN([m + p / 2 - u, v], epsilon), ...normPolyRealRootsN([m + p / 2 + u, -v], epsilon)];
	}
	return roots3.map(r => r - k[3] / 4);
}

function normPolyRealRootsN(k: number[], epsilon: number): number[] {
	let zeros = 0;
	for (const i in k) {
		if (k[i] !== 0) {
			zeros = +i;
			break;
		}
	}

	return zeros > 0
		? insertSorted(checkEven(k.slice(zeros)), 0)
		: checkEven(k);

	function checkEven(k: number[]) {
		const gcd = gcdPowers(k, true);
		if (gcd > 1) {
			// k(t) = P(t^gcd), so what normal() finds are the roots of P -- the values of t^gcd, not of t. Each
			// has to be brought back down by its gcd-th root (the square root the gcd == 2 case used to spell
			// out, until generalising it to arbitrary gcd dropped it). Only an odd gcd has a real root for a
			// negative value, and an even one needs the value positive to have any
			const u = normal(onlyPowers(k, gcd));
			if ((gcd % 2) === 0) {
				const r = u.filter(r => r > 0).map(r => Math.pow(r, 1 / gcd));
				return [...r.map(r => -r).reverse(), ...r];
			}
			return u.map(r => Math.sign(r) * Math.pow(Math.abs(r), 1 / gcd));
		}

		return normal(k);
	}

	function normal(k: number[]): number[] {
		switch (k.length) {
			case 1:
				return [-k[0]];

			case 2: {
				// the root farther from 0 first, then the nearer from their product: their difference would cancel
				const e = k[1] * 0.5;
				const d = e * e - k[0];
				if (d > 0) {
					const q = -e - real.copySign(Math.sqrt(d), e), r = k[0] / q;
					return q < r ? [q, r] : [r, q];
				} else if (d == 0) {
					return [-e];
				} else {
					return [];//[-e, Math.sqrt(-d)];
				}
			}
			case 3: {
				// the root farthest from 0 is the formula's surest, polished; the others are the quadratic left when it is divided out,
				// from whichever coefficients do not cancel (where one root is huge beside the others, the formula loses those)
				const	r	= cubicFormula(k);
				let		x	= r.reduce((a, b) => Math.abs(b) > Math.abs(a) ? b : a);
				for (let i = 0; i < 8; i++) {
					const	f = ((x + k[2]) * x + k[1]) * x + k[0], df = (3 * x + 2 * k[2]) * x + k[1], step = df ? f / df : 0;
					x -= step;
					if (Math.abs(step) <= 1e-15 * Math.abs(x))
						break;
				}
				if (!x)
					return r;
				// x³ + k2 x² + k1 x + k0 = (x - r)(x² + p x + q)
				const	q	= -k[0] / x, p = x * x >= Math.abs(q) ? (q - k[1]) / x : k[2] + x;
				const	rest = normal([q, p]);
				return rest.includes(x) ? rest : insertSorted(rest, x);
			}
			case 4: {
				// as for a cubic: the real root farthest from 0, polished, and the cubic left when it is divided out
				const	r	= quarticFormula(k, epsilon);
				if (!r.length)
					return r;
				let		x	= r.reduce((a, b) => Math.abs(b) > Math.abs(a) ? b : a);
				for (let i = 0; i < 8; i++) {
					const	f = (((x + k[3]) * x + k[2]) * x + k[1]) * x + k[0], df = ((4 * x + 3 * k[3]) * x + 2 * k[2]) * x + k[1], step = df ? f / df : 0;
					x -= step;
					if (Math.abs(step) <= 1e-15 * Math.abs(x))
						break;
				}
				if (!x)
					return r;
				// x⁴ + k3 x³ + k2 x² + k1 x + k0 = (x - r)(x³ + a x² + b x + c), from the end that does not cancel
				let		a: number, b: number, c: number;
				if (x * x * x * x >= Math.abs(k[0])) {
					c = -k[0] / x;
					b = (c - k[1]) / x;
					a = (b - k[2]) / x;
				} else {
					a = k[3] + x;
					b = k[2] + x * a;
					c = k[1] + x * b;
				}
				const	rest = normal([c, b, a]);
				return rest.includes(x) ? rest : insertSorted(rest, x);
			}

			default: {
				const pN = new polynomialN(k);
				const d1 = pN.deriv();
				const d2 = d1.deriv();
				// rounding in the Sturm sequence can count roots where the polynomial only comes near 0 (a complex pair close to the
				// axis): each is kept only if it changes sign across its interval, or is 0 to within the rounding of evaluating it
				const	slack	= (x: number) => 4 * k.length * Number.EPSILON * k.reduceRight((s, c) => s * Math.abs(x) + Math.abs(c), 1);
				return sturmIsolateIntervalsN(pN).flatMap(i => {
					const	x = halleyN(pN, d1, d2, bisectRootN(pN, i.min, i.max, epsilon));
					return pN.evaluate(i.min) * pN.evaluate(i.max) < 0 || Math.abs(pN.evaluate(x)) <= slack(x) ? [x] : [];
				});
			}
		}
	}
}


function normPolyRealRootsT<T extends scalarExt<T>>(k: T[], epsilon: T): T[] {
	const zero = k[0].scale(0);

	let zeros = 0;
	for (const i in k) {
		if (k[i].sign() !== 0) {
			zeros = +i;
			break;
		}
	}

	return zeros > 0
		? insertSorted(checkEven(k.slice(zeros)), zero, (a: T, b: T) => a.lt(b))
		: checkEven(k);

	function checkEven(k: T[]): T[] {
		const gcd = gcdPowersT(k, true);
		if (gcd > 1) {
			let r = normal(onlyPowers(k, gcd));
			r = r.map(r => r.rpow(1, gcd));
			return (gcd % 2) === 0
				? [...r.map(r => r.neg()).reverse(), ...r]
				: r;
		}
		return normal(k);
	}

	function normal(k: T[]): T[] {
		switch (k.length) {
			case 1:
				return [k[0].neg()];

			case 2: {
				const e = k[1].scale(0.5);
				const d = e.mul(e).sub(k[0]);
				switch (d.sign()) {
					default:
					case 1: {
						const r = d.sqrt();
						return [r.neg().sub(e), r.sub(e)];
					}
					case 0:
						return [e.neg()];
					case -1:
						return [];//[-e, Math.sqrt(-d)];
				}
			}
			case 3: {
				const	e	= k[2].scale(1 / 3);
				const	f	= e.mul(e).sub(k[1].scale(1 / 3));
				const	g	= e.mul(k[1]).sub(k[0]).scale(0.5).sub(e.mul(e).mul(e));
				const	h	= g.mul(g).sub(f.mul(f).mul(f));
			
				switch (h.sign()) {
					case -1: {
						//3 real roots - use complex cube roots
						const	rh = h.abs().sqrt();
						const	x = complexT(g, rh).rpow(1, 3);
						const	y = complexT(g, rh.neg()).rpow(1, 3);
						const	half	= k[0].from(1).div(k[0].from(2));
						const	sqrt3	= k[0].from(3).rpow(1, 2);
						return [
							x.r.add(y.r).sub(e),
							x.r.add(y.r).neg().sub(x.i.sub(y.i).mul(sqrt3)).mul(half).sub(e),
							x.r.add(y.r).neg().add(x.i.sub(y.i).mul(sqrt3)).mul(half).sub(e),
						];
					}
					default:
					case 1: {
						//1 real root, 2 imaginary (y + iz) & (y - iz)
						const	rh = h.sqrt();
						const	x = g.add(rh).rpow(1, 3);
						const	y = g.sub(rh).rpow(1, 3);
						return [x.add(y).sub(e)];
					}
					case 0: {
						//3 real and equal
						return [k[0].neg().rpow(1, 3)];
					}
				}
			}
			case 4: {
				//  substitute x = y - A/4 to eliminate cubic term:
				//	x^4 + px^2 + qx + r = 0
				const a2	= k[3].mul(k[3]);
				const p		= k[2].sub(a2.scale(3 / 8));
				const q		= a2.mul(k[3]).scale(1 / 8).sub(k[3].mul(k[2]).scale(1 / 2)).add(k[1]);
				const t		= a2.mul(a2).scale(-3 / 256).add(a2.mul(k[2]).scale(1 / 16)).sub(k[3].mul(k[1]).scale(1 / 4)).add(k[0]);

				//const px8	= k[2].scale(8).sub(a2.scale(3));
				//const qx8	= a2.mul(k[3]).sub(k[3].mul(k[2]).scale(4)).add(k[1].scale(8));
				//const tx256	= a2.mul(a2).scale(-3).add(a2.mul(k[2]).scale(16)).sub(k[3].mul(k[1]).scale(64)).add(k[0].scale(256));

				let roots3;
				if (hasop('lt')(t) && t.abs().lt(epsilon)) {
					// no absolute term: y(y^3 + py + q) = 0
					roots3 = [zero, ...normPolyRealRootsT([q, p, zero], epsilon)];
				} else {
					// solve the resolvent cubic ...
					const r 	= normPolyRealRootsT([q.mul(q).scale(-1 / 8), p.mul(p).scale(1 / 4).sub(t), p], epsilon);
					const m 	= gen.max(...r);
					const v 	= m.scale(2).sqrt();
					const u 	= q.div(m.scale(8).sqrt());
					roots3 = [...normPolyRealRootsT([m.add(p.scale(0.5)).sub(u), v], epsilon), ...normPolyRealRootsT([m.add(p.scale(0.5)).add(u), v.neg()], epsilon)];
				}
				return roots3.map(r => r.sub(k[3].scale(1 / 4)));
			}

			default: {
				const pN = PolynomialN(k);
				const d1 = pN.deriv();
				const d2 = d1.deriv();
				return sturmIsolateIntervalsT(pN, epsilon).map(i => halleyT(pN, d1, d2, bisectRootT(pN, i.min, i.max, epsilon)));
			}
		}
	}
}

function sturmIsolateIntervalsN(pN: polynomialN) {
	const n = pN.degree();
	if (n === 0)
		return [] as real.extent[];

	const seq: polynomial[] = [];
	let p0 = new polynomial([...pN.c, 1]);
	let p1 = pN.deriv();
	seq.push(p0.dup(), p1.dup());

	while (p1.degree() >= 0) {
		p0.divmod(p1);
		if (p0.degree() < 0)
			break;

		// push -r
		for (let i = 0; i < p0.c.length; i++)
			p0.c[i] = -p0.c[i];

		seq.push(p0.dup());
		[p0, p1] = [p1, p0];
	}

	function signChangesAt(x: number) {
		let prev = 0;
		let changes = 0;
		for (const p of seq) {
			let s = Math.sign(p.evaluate(x));
			if (s === 0) {
				const eps = Math.max(1e-12, Math.abs(x) * 1e-12);
				s = Math.sign(p.evaluate(x + eps));
				if (s === 0)
					continue;
			}
			if (prev !== 0 && s !== prev)
				changes++;
			prev = s;
		}
		return changes;
	}

	function countRootsInInterval(a: number, b: number) {
		return Math.abs(signChangesAt(a) - signChangesAt(b));
	}
	
	const bounds = realBoundN(pN);
	let lower = bounds.min;
	let upper = bounds.max;
	let count = countRootsInInterval(lower, upper);

	const stack: [number, number, number][] = [];
	const intervals: real.extent[] = [];

	for (;;) {
		while (count > 1) {
			const mid = 0.5 * (lower + upper);
			// no float between them: a multiple root, or roots rounding cannot tell apart, which is one root here
			if (!(lower < mid && mid < upper)) {
				count = 1;
				break;
			}
			const lowerCount = countRootsInInterval(lower, mid);
			if (lowerCount < count)
				stack.push([mid, upper, count - lowerCount]);
			upper = mid;
			count = lowerCount;
		}

		if (count === 1)
			intervals.push(new real.extent(lower, upper));

		if (stack.length == 0)
			break;
		[lower, upper, count] = stack.pop()!;
	}

	return intervals;
}

function sturmIsolateIntervalsT<T extends scalar<T>>(pN: PolynomialN<T>, epsilon: T): gen.extent<T>[] {
	const n = pN.degree();
	if (n === 0)
		return [];

	if (n === 1) {
		const root = pN.c[0].neg();
		return [new gen.extent(root, root)];
	}

	// Build Sturm sequence
	const seq: Polynomial<T>[] = [];
	let p0 = Polynomial<T>([...pN.c, pN.c[0].from(1)]);
	let p1 = pN.deriv();
	seq.push(p0.dup(), p1.dup());

	while (p1.degree() >= 0) {
		p0.divmod(p1);
		if (p0.degree() < 0)
			break;

		// push -r
		for (let i = 0; i < p0.c.length; i++)
			p0.c[i] = p0.c[i].neg();

		seq.push(p0.dup());
		[p0, p1] = [p1, p0];
	}

	function SignChanges(x: T) {
		let prev = 0;
		let changes = 0;
		for (const p of seq) {
			let s = p.evaluate(x).sign();
			if (s === 0) {
				// if polynomial evaluates to zero, use sign of nearby point
				const eps = gen.max(x.from(1e-12), x.abs().scale(1e-12));//Math.max(1e-12, Math.abs(x) * 1e-12);
				s = p.evaluate(x.add(eps)).sign();
				if (s === 0)
					continue;
			}
			if (prev !== 0 && s !== prev)
				changes++;
			prev = s;
		}
		return changes;
	}

	function countRootsInInterval(a: T, b: T) {
		const va = SignChanges(a);
		const vb = SignChanges(b);
		return Math.abs(va - vb);
	}

	const bounds = realBoundT(pN);
	let lower = asScalarT(epsilon, bounds.min).sub(epsilon);
	let upper = asScalarT(epsilon, bounds.max).add(epsilon);
	let count = countRootsInInterval(lower, upper);

	const stack: [T, T, number][] = [];
	const intervals: gen.extent<T>[] = [];

	for (;;) {
		while (count > 1) {
			// split interval
			const mid = lower.add(upper).scale(0.5);
			// nothing between them in T's precision: a multiple root, or roots rounding cannot tell apart, which is one root here
			if (!(lower.lt(mid) && mid.lt(upper))) {
				count = 1;
				break;
			}
			const lowerCount = countRootsInInterval(lower, mid);
			if (lowerCount < count)
				stack.push([mid, upper, count - lowerCount]);
			upper = mid;
			count = lowerCount;
		}

		if (count === 1)
			intervals.push(new gen.extent(lower, upper));
				
		if (stack.length == 0)
			break;
		[lower, upper, count] = stack.pop()!;
	}

	return intervals;
}

//-----------------------------------------------------------------------------
//	complex roots
//-----------------------------------------------------------------------------

function normPolyComplexRootsN(k: number[], epsilon: number): complex[] {
	let zeros = 0;
	for (const i in k) {
		if (k[i] !== 0) {
			zeros = +i;
			break;
		}
	}

	return zeros > 0
		? [...checkEven(k.slice(zeros)), complex.zero()]
		: checkEven(k);

	function checkEven(k: number[]): complex[] {
		if (k[1] === 0) {
			const gcd = gcdPowers(k, true);
			if (gcd > 1) {
				// k(t) = P(t^gcd), so every gcd-th root of each root u of P is a root of k: the principal one
				// rpow gives, turned through all gcd-th roots of unity. The real solve above keeps only the real
				// ones of those -- one for an odd gcd, a +/- pair for an even one
				const turn = complex.fromPolar(1, 2 * Math.PI / gcd);
				return normal(onlyPowers(k, gcd)).flatMap(u => {
					const root	= u.rpow(1, gcd);
					const roots	= [root];
					for (let j = 1, z = root.mul(turn); j < gcd; j++, z = z.mul(turn))
						roots.push(z);
					return roots;
				});
			}
		}
		return normal(k);
	}

	function normal(k: number[]): complex[] {
		switch (k.length) {
			case 1:
				return [complex(-k[0])];

			case 2: {
				const e = k[1] * 0.5;
				const d = e * e - k[0];
				if (d > 0) {
					const r = Math.sqrt(d);
					return [complex(-r - e), complex(r - e)];
				}
				return d == 0 ? [complex(-e)] : complex.conjugatePair(complex(-e, Math.sqrt(-d)));
			}
			case 3: {
				const	e	= k[2] / 3;
				const	f	= e * e - k[1] / 3;
				const	g	= (e * k[1] - k[0]) / 2 - e * e * e;
				const	h	= g * g - f * f * f;
			
				if (h < 0) {
					//3 real roots
					const	angle	= Math.atan2(real.copySign(Math.sqrt(-h), g), g) / 3;
					const	c		= Math.cos(angle), s = Math.sin(angle);
					const	rf		= Math.sqrt(f);
					return	[
						complex(2 * c * rf - e),
						complex((-c - sqrt3 * s) * rf - e),
						complex((-c + sqrt3 * s) * rf - e),
					];
			
				} else if (h > 0) {
					//1 real root, 2 imaginary (y + iz) & (y - iz)
					const	rh = Math.sqrt(h);
					const	x = Math.cbrt(g + rh);
					const	y = Math.cbrt(g - rh);
					return [complex(x + y - e), ...complex.conjugatePair(complex(-0.5 * (x + y) - e, sqrt3 / 2 * (x - y)))];
				} else {
					//3 real and equal
					return [complex(Math.cbrt(-k[0]))];
				}
			}
			case 4: {
				//  substitute x = y - A/4 to eliminate cubic term:
				//	x^4 + px^2 + qx + r = 0
				const a2	= k[3] * k[3];
				const p		= k[2] - 3 * a2 / 8;
				const q		= a2 * k[3] / 8 - k[3] * k[2] / 2 + k[1];
				const t		= -3 * a2 * a2 / 256 + a2 * k[2] / 16 - k[3] * k[1] / 4 + k[0];

				let roots3: complex[];
				if (Math.abs(t) < epsilon) {
					// no absolute term: y(y^3 + py + q) = 0
					roots3	= [complex.zero(), ...normPolyComplexRootsN([q, p, 0], epsilon)];
				} else {
					// solve the resolvent cubic ...
					const r	= normPolyRealRootsN([-q * q / 8, p * p / 4 - t, p], epsilon);
					const m = Math.max(...r);
					const v = Math.sqrt(m * 2);
					const u = q / Math.sqrt(m * 8);
					roots3 = [...normPolyComplexRootsN([m + p / 2 - u, v], epsilon), ...normPolyComplexRootsN([m + p / 2 + u, -v], epsilon)];
				}
				return roots3.map(r => complex(r.r - k[3] / 4, r.i));
			}
			
			default:
				return aberthN(new polynomialN(k));
		}
	}	
}


function normPolyComplexRootsT<T extends scalarExt<T> & hasop<'mag'>>(k: T[], epsilon: T): complexT<T>[] {
	const zero = k[0].scale(0);

	let zeros = 0;
	for (const i in k) {
		if (k[i].sign() !== 0) {
			zeros = +i;
			break;
		}
	}

	return zeros > 0
		? [...checkEven(k.slice(zeros)), complexT(zero, zero)]
		: checkEven(k);

	function checkEven(k: T[]): complexT<T>[] {
		if (k[1]?.sign() === 0) {
			const gcd = gcdPowersT(k, true);
			if (gcd > 1) {
				// as in the numeric solve above: each root u of P carries every gcd-th root of itself, so the
				// principal one is turned through the gcd-th roots of unity to reach them all
				const t		= 2 * Math.PI / gcd;
				const turn	= complexT(k[0].from(Math.cos(t)), k[0].from(Math.sin(t)));
				return normal(onlyPowers(k, gcd)).flatMap(u => {
					const root	= u.rpow(1, gcd);
					const roots	= [root];
					for (let j = 1, z = root.mul(turn); j < gcd; j++, z = z.mul(turn))
						roots.push(z);
					return roots;
				});
			}
		}
		return normal(k);
	}

	function normal(k: T[]): complexT<T>[] {
		switch (k.length) {
			case 1:
				return [complexT(k[0].neg(), zero)];

			case 2: {
				const e = k[1].scale(0.5);
				const d = e.mul(e).sub(k[0]);
				if (!(d.sign() <= 0)) {
					const r = d.sqrt();
					return [complexT(r.neg().sub(e), zero), complexT(r.sub(e), zero)];
				} else if (d.sign() === 0) {
					return [complexT(e.neg(), zero)];
				} else {
					return complexT.conjugatePair(complexT(e.neg(), d.neg().sqrt()));
				}
			}
			case 3: {
				const	e	= k[2].scale(1 / 3);
				const	f	= e.mul(e).sub(k[1].scale(1 / 3));
				const	g	= e.mul(k[1]).sub(k[0]).scale(0.5).sub(e.mul(e).mul(e));
				const	h	= g.mul(g).sub(f.mul(f).mul(f));
			
				switch (h.sign()) {
					case -1: {
						//3 real roots
						const	s0		= gen.copySign(h.neg().sqrt(), g);
						const	angle	= hasStatic(s0, 'atan2')?.(s0, g).div(3) ?? Math.atan2(Number(s0), Number(g)) / 3;
						const	c		= hasStatic(s0, 'cos')?.(angle) ?? k[0].from(Math.cos(angle));
						const	s		= hasStatic(s0, 'sin')?.(angle) ?? k[0].from(Math.sin(angle));
						const	rf		= f.sqrt();
						return [
							complexT(c.scale(2).mul(rf).sub(e), zero),
							complexT((c.neg().sub(s.scale(sqrt3))).mul(rf).sub(e), zero),
							complexT((c.neg().add(s.scale(sqrt3))).mul(rf).sub(e), zero),
						];
					}
					default:
					case 1: {
						//1 real root, 2 imaginary (y + iz) & (y - iz)
						const	rh = h.sqrt();
						const	x = g.add(rh).rpow(1, 3);
						const	y = g.sub(rh).rpow(1, 3);
						return [complexT(x.add(y).sub(e), zero), ...complexT.conjugatePair(complexT(x.add(y).scale(-0.5).sub(e), y.sub(x).scale(sqrt3 / 2)))];
					}
					case 0: {
						//3 real and equal
						return [complexT(k[0].neg().rpow(1, 3), zero)];
					}
				}
			}
			case 4: {
				//  substitute x = y - A/4 to eliminate cubic term:
				//	x^4 + px^2 + qx + r = 0
				const a2	= k[3].mul(k[3]);
				const p		= k[2].sub(a2.scale(3 / 8));
				const q		= a2.mul(k[3]).scale(1 / 8).sub(k[3].mul(k[2]).scale(1 / 2)).add(k[1]);
				const t		= a2.mul(a2).scale(-3 / 256).add(a2.mul(k[2]).scale(1 / 16)).sub(k[3].mul(k[1]).scale(1 / 4)).add(k[0]);

				let roots3: complexT<T>[];
				if (hasop('lt')(t) && t.abs().lt(epsilon)) {
					// no absolute term: y(y^3 + py + q) = 0
					roots3	= [complexT(zero, zero), ...normPolyComplexRootsT([q, p, zero], epsilon)];
				} else {
					// solve the resolvent cubic ...
					const r = normPolyRealRootsT([q.neg().mul(q).scale(1 / 8), p.mul(p).scale(1 / 4).sub(t), p], epsilon);
					const m = gen.max(...r);
					const v = m.scale(2).sqrt();
					const u = q.div(m.scale(8).sqrt());
					roots3 = [...normPolyComplexRootsT([m.add(p.scale(0.5)).sub(u), v], epsilon), ...normPolyComplexRootsT([m.add(p.scale(0.5)).add(u), v.neg()], epsilon)];
				}
				return roots3.map(r => complexT(r.r.sub(k[3].scale(1 / 4)), r.i));
			}

			default:
				return aberthT(new polynomialNT<T>(k));
		}
	}
}

function aberthN(poly: PolynomialN<number> | PolynomialN<complex>, tolerance = 1e-6, maxIterations = 100) {
	const n			= poly.degree();
	const dpoly		= poly.deriv();
	const radius	= poly.is(real.is) ? complexBound(poly) : complexBound(poly);
	const roots		= Array.from({length: n}, (_, i) => complex.fromPolar(radius, 2 * Math.PI * i / n));

	for (let iter = 0; iter < maxIterations; iter++) {
		let maxCorrection = 0;
		for (let i = 0; i < roots.length; i++) {
			const root		= roots[i];
			const p_root	= poly.evaluate(root as any) as complex;
			const dp_root	= dpoly.evaluate(root as any) as complex;
			
			let sum		= complex.zero();
			for (let j = 0; j < roots.length; j++) {
				if (i !== j)
					sum = sum.add(root.sub(roots[j]).recip());
			}
			const correction	= p_root.div((dp_root.sub(p_root.mul(sum))));
			roots[i]			= roots[i].sub(correction);
			maxCorrection		= Math.max(maxCorrection, Math.abs(correction.r) + Math.abs(correction.i));
		}
		if (maxCorrection < tolerance)
			break;
	}
	return roots;
}

function aberthT<S extends complexOps<S> & hasop<'lt'|'from'|'mag'>, T extends S & coeffOps<T> & (complexT<S> | hasop<'rpow'>)>(poly: polynomialNT<T>, tolerance?: S, maxIterations = 100) {
	const from		= poly.is(isInstanceMaker(complexT)) ? (poly.c[0].r as S).from : poly.c[0].from;
	const n			= poly.degree();
	const zero		= from(0);
	const czero		= complexT<S>(zero, zero);
	const dpoly 	= poly.deriv();

	const radius	= complexBound(poly);
	const roots		= Array.from({length: n}, (_, i) => complexT.fromPolar(radius, 2 * Math.PI * i / n));

	tolerance ??= from(1e-6);

	for (let iter = 0; iter < maxIterations; iter++) {
		let maxCorrection = zero;
		for (let i = 0; i < n; i++) {
			const root		= roots[i];
			const p_root	= poly.evaluate(root);
			const dp_root	= dpoly.evaluate(root);

			let sum		= czero;
			for (let j = 0; j < roots.length; j++) {
				if (i !== j)
					sum = sum.add(root.sub(roots[j]).recip());
			}
			const correction	= p_root.div((dp_root.sub(p_root.mul(sum))));
			roots[i]			= roots[i].sub(correction);
			maxCorrection		= gen.max(maxCorrection, correction.abs());
		}
		if (maxCorrection.lt(tolerance))
			break;
	}
	return roots;
}

//-----------------------------------------------------------------------------
// Integer/Rational Root Theorem extractor
//-----------------------------------------------------------------------------

function rationalRoots<T extends polyType & canop<'divmod'>>(p: Polynomial<T> | PolynomialN<T>) {
	return squareFreeFactorization(p).map(({factor,  multiplicity}) =>
		Array(multiplicity).fill(squareFreeRationalRoots(integerPolynomial(factor))).flat()
	).flat().sort((a, b) => a.compare(b));
}

export function squareFreeRationalRoots<T extends builtinNumber>(pI: Polynomial<T>): rationalRoot<T>[] {
	return pI && pI.degree() > 0
		? (pI.is(big.is) ? squareFreeRationalRootsB(pI) : squareFreeRationalRootsI(pI as Polynomial<number>)) as any
		: [];
}

function checkRationalRoot(p: Polynomial<number>, r: rational): [number, number] {
	let	i		= p.degree();
	let acc1	= p.c[i];
	let acc2	= p.c[i];
	for (let denPow = r.den; i--; denPow *= r.den) {
		const c = p.c[i] * denPow;
		acc1 = acc1 *  r.num + c;
		acc2 = acc2 * -r.num + c;
	}
	return [acc1, acc2];
}
function checkRationalRootB(p: Polynomial<bigint>, r: rationalB): [bigint, bigint] {
	let	i		= p.degree();
	let acc1	= p.c[i];
	let acc2	= p.c[i];
	for (let denPow = r.den; i--; denPow *= r.den) {
		const c = p.c[i] * denPow;
		acc1 = acc1 *  r.num + c;
		acc2 = acc2 * -r.num + c;
	}
	return [acc1, acc2];
}
function checkRationalRootT<T extends rationalOps<T>>(p: Polynomial<T>, r: rationalT<T>): [T, T] {
	let	i		= p.degree();
	let acc1	= p.c[i];
	let acc2	= p.c[i];
	for (let denPow = r.den; i--; denPow = denPow.mul(r.den)) {
		const c = p.c[i].mul(denPow);
		acc1 = acc1.mul(r.num).add(c);
		acc2 = acc2.mul(r.num).neg().add(c);
	}
	return [acc1, acc2];
}

function squareFreeRationalRootsI(p: Polynomial<number>): rational[] {
	const roots: rational[] = [];
/* done by squareFree
	if (p.c[0] === 0) {
		roots.push(rational(0));
		p.syntheticDiv(0);
	}
*/
	if (p.degree() > 1) {
		const num		= Math.abs(p.c[0]), den = Math.abs(p.leadCoeff());
		const bound 	= complexBound(p.normalise()) * den;
		for (const n of new factorisationI(num * den as integer).divisors()) {
			if (n > bound || p.degree() < 2)
				break;

			const r = rational(n, den);
			const [acc1, acc2] = checkRationalRoot(p, r);

			if (acc1 === 0) {
				roots.push(r);
				p.syntheticDiv(r);
			}
			if (acc2 === 0) {
				const r2 = r.neg();
				roots.push(r2);
				p.syntheticDiv(r2);
			}
		}
	}
	if (p.degree() === 1) {
		roots.push(rational(-(p.c[0] ?? 0), p.c[1]));
		p.c = [0];
	}
	return roots;
}

function squareFreeRationalRootsB(p: Polynomial<bigint>): rationalB[] {
	const roots: rationalB[] = [];

/* done by squareFree
	if (p.c[0] === 0n) {
		roots.push(rationalB(0n));
		p.syntheticDiv(0n);
	}
*/
	if (p.degree() > 1) {
		const num	= big.abs(p.c[0]), den = big.abs(p.leadCoeff());
		const bound = complexBound(p.normalise()) * Number(den);
		for (const n of new factorisationB(num * den).divisors()) {
			if (n > bound || p.degree() < 2)
				break;

			const r = rationalB(n, den);
			const [acc1, acc2] = checkRationalRootB(p, r);

			if (acc1 === 0n) {
				roots.push(r);
				p.syntheticDiv(r);
			}
			if (acc2 === 0n) {
				const r2 = r.neg();
				roots.push(r2);
				p.syntheticDiv(r2);
			}
		}
	}
	if (p.degree() === 1) {
		roots.push(rationalB(-p.c[0], p.c[1]));
		p.c = [0n];
	}
	return roots;
}

//-----------------------------------------------------------------------------
//	Legendre polynomial and roots
//-----------------------------------------------------------------------------

export function legendrePolynomial(n: number): Polynomial<number> {
	let P0 = Polynomial<number>([1]);
	if (n === 0)
		return P0;

	let P1 = Polynomial<number>([0, 1]);
	for (let k = 2; k <= n; ++k)
		[P0, P1] = [P1, Polynomial<number>([0, 1]).mul(P1).scale(2 * k - 1).sub(P0.scale(k - 1)).scale(1 / k)];

	return P1;
}

export function legendreTable(n: number): [number, number][] {
	const P		= legendrePolynomial(n);
	const dP	= P.deriv();
	// roots returns x_i in [-1, 1]
	return P.realRoots().map(x => [x, 2 / ((1 - x * x) * (dP.evaluate(x) ** 2))]);
}
