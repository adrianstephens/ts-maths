import { groupOps, arithmeticOps, scalar, scalarExt, hasop, type extentI} from './core.js';
import { tempMatN, tempMatT } from './linear.js';

// Core axis types
export const E2	= ['x','y'] as const;
export type E2 = typeof E2[number];

export const E3	= ['x','y','z'] as const;
export type E3 = typeof E3[number];

export const E4	= ['x','y','z','w'] as const;
export type E4 = typeof E4[number];

export const E5	= ['x','y','z','w','c5'] as const;
export type E5	= typeof E5[number];

export const E6	= ['x','y','z','w','c5','c6'] as const;
export type E6	= typeof E6[number];

export type vec<T, E extends string> = {
	[K in E]: T
};
export function vec<T, E extends string>(e: readonly E[], ...v: T[]) {
 	return Object.fromEntries(e.map((k, i) => [k, (v[i] ?? (0 as unknown as T))])) as vec<T, E>;
}

type vecKeys<V, T> = { [K in keyof V]: V[K] extends T ? K : never }[keyof V] & string;
const axisKeys = ['x', 'y', 'z', 'w', 'c5', 'c6'];

function nextKeys(keys: E2[]): E3;
function nextKeys(keys: E3[]): E4;
function nextKeys(keys: E4[]): E5;
function nextKeys(keys: E5[]): E6;
function nextKeys<E extends string>(keys: readonly E[]) : string[];
function nextKeys<E extends string>(keys: readonly E[]) { return [...keys, axisKeys[keys.length]] as any; }

//-----------------------------------------------------------------------------
// swizzles
//-----------------------------------------------------------------------------

type swiz2<T2, E extends string> = { [K in`${E}${E}`]: T2; };
type swiz3<T3, T2, E extends string> = swiz2<T2, E> & { [K in`${E}${E}${E}`]: T3; };
type swiz4<T4, T3, T2, E extends string> = swiz3<T3, T2, E> & { [K in`${E}${E}${E}${E}`]: T4; }

function make_swizzle2<O>(x: keyof O, y: keyof O, set: boolean, make: (x: any, y: any) => any): [string, PropertyDescriptor] {
	return [(x as string) + (y as string), {
		get(this: O) { return make(this[x], this[y]); },
		...(set ? { set(this: O, v: vec<any, E2>) { this[x] = v.x; this[y] = v.y; } } : {})
	}];
}
function make_swizzles2<T>(fields: readonly string[], make2: (x: T, y: T) => any) {
	const props: [string, PropertyDescriptor][] = [];

	for (const x of fields) {
		for (const y of fields)
			props.push(make_swizzle2(x, y, x !== y, make2));
	}
	return props;
}

function make_swizzle3<O>(x: keyof O, y: keyof O, z: keyof O, set: boolean, make: (x: any, y: any, z: any) => any): [string, PropertyDescriptor] {
	return [(x as string) + (y as string) + (z as string), {
		get(this: O) { return make(this[x], this[y], this[z]); },
		...(set ? { set(this: O, v: vec<any, E3>) { this[x] = v.x; this[y] = v.y; this[z] = v.z; } } : {})
	}];
}
function make_swizzles3<T>(fields: readonly string[], make2: (x: T, y: T) => any, make3: (x: T, y: T, z: T) => any) {
	const props: [string, PropertyDescriptor][] = [];

	for (const x of fields) {
		for (const y of fields) {
			const set2 = x !== y;
			props.push(make_swizzle2(x, y, set2, make2));
			for (const z of fields)
				props.push(make_swizzle3(x, y, z, set2 && x !== z && y !== z, make3));
		}
	}
	return props;
}

function make_swizzle4<O>(x: keyof O, y: keyof O, z: keyof O, w: keyof O, set: boolean, make: (x: any, y: any, z: any, w: any) => any): [string, PropertyDescriptor] {
	return [(x as string) + (y as string) + (z as string) + (w as string), {
		get(this: O) { return make(this[x], this[y], this[z], this[w]); },
		...(set ? { set(this: O, v: vec<any, E4>) { this[x] = v.x; this[y] = v.y; this[z] = v.z; this[w] = v.w; } } : {})
	}];
}
function make_swizzles4<T, T2, T3, T4>(fields: readonly string[], make2: (x: T, y: T) => T2, make3: (x: T, y: T, z: T) => T3, make4: (x: T, y: T, z: T, w: T) => T4) {
	const props: [string, PropertyDescriptor][] = [];

	for (const x of fields) {
		for (const y of fields) {
			const set2 = x !== y;
			props.push(make_swizzle2(x, y, set2, make2));
			for (const z of fields) {
				const set3 = set2 && x !== z && y !== z;
				props.push(make_swizzle3(x, y, z, set3, make3));
				for (const w of fields)
					props.push(make_swizzle4(x, y, z, w, set3 && x !== w && y !== w && z !== w, make4));
			}
		}
	}
	return props;
}

//-----------------------------------------------------------------------------
// vector operations
//-----------------------------------------------------------------------------

type crossResult<C, S = scalarOf<C>> =
	C extends {w: any}	? never
	: C extends {z: any}	? C
	: S;

export interface vops<C extends vops<C, S>, S = any> extends arithmeticOps<C, S>, hasop<'abs'|'min'|'max'|'eq'> {
//export interface vops<C extends vops<C, S>, S = any> extends ops<C, S> {
	create(...args: S[]): C;
	_values:			S[];

	dup():				C;
	neg(): 				C;
	scale(b: S):		C;
	add(b: C): 			C;
	sub(b: C): 			C;
	mul(b: C):			C;
	div(b: C):			C;

	abs():				C;
	min(b: C):			C;
	max(b: C):			C;
	eq(b: C):			boolean;
	
	dot(b: C):			S;
	perp():				C;

	lensq(): 			S;
	len(): 				S;
	mag(): 				number | scalarExt<any>;
	selfScale(b: S): 	void;
	selfMul(b: C): 		void;
	selfAdd(b: C): 		void;
	selfSub(b: C): 		void;
	clamp(min: C, max: C):	C;
	cross(b: C): 		crossResult<C, S>;
	extent():			extentV<C>;		// just this point, as its own kind of extent
}

type scalarOf<C> = C extends vops<any, infer S> ? S : number;
export type vector<E extends string, S = number> = vec<S, E> & vops<vector<E, S>, S>;

//-----------------------------------------------------------------------------
// general vector type over numbers
//-----------------------------------------------------------------------------

export function vector<E extends string>(e: readonly E[], ...v: number[]) {
	return (new vecImp<E>(vec(e, ...v))) as vector<E>;
}
function _cross2(a: number[], b: number[]): number {
	return a[0] * b[1] - a[1] * b[0];
}
function _cross3(a: number[], b: number[]): number[] {
	return [
		a[1] * b[2] - a[2] * b[1],
		a[2] * b[0] - a[0] * b[2],
		a[0] * b[1] - a[1] * b[0],
	];
}

abstract class vecBase<E extends string> implements vops<vector<E>, number> {
	private keys()		{ return Object.keys(this) as E[]; }
	private entries()	{ return Object.entries(this) as [E, number][]; }
	private asVec()		{ return this as vec<number, E>; }

	abstract create(...args: number[]): vector<E>;
	get _values(): number[]	{ return Object.values(this) as number[]; }

	dup() 					{ return this.create(...this._values); }
	neg() 					{ return this.create(...this._values.map(x => -x)); }
	abs() 					{ return this.create(...this._values.map(x => Math.abs(x))); }
	scale(b: number) 		{ return this.create(...this._values.map(x => x * b)); }
	mul(b: vector<E>) 		{ return this.create(...this.entries().map(([k, v]) => v * b[k])); }
	div(b: vector<E>) 		{ return this.create(...this.entries().map(([k, v]) => v / b[k])); }
	add(b: vector<E>) 		{ return this.create(...this.entries().map(([k, v]) => v + b[k])); }
	sub(b: vector<E>) 		{ return this.create(...this.entries().map(([k, v]) => v - b[k])); }
	min(b: vector<E>) 		{ return this.create(...this.entries().map(([k, v]) => Math.min(v, b[k]))); }
	max(b: vector<E>) 		{ return this.create(...this.entries().map(([k, v]) => Math.max(v, b[k]))); }
	eq(b: vector<E>) 		{ return this.entries().every(([k, v]) => v === b[k]); }
	dot(b: vector<E>) 		{ return this.entries().reduce((acc, [k, v]) => acc + v * b[k], 0); }
	perp() 					{
		const comps = this._values;
		const i = comps.reduce((minI, c, k) => Math.abs(c) < Math.abs(comps[minI]) ? k : minI, 0);
		const x = comps[i] / this.lensq();
		return this.create(...comps.map((c, j) => (j === i ? 1 : 0) - x * c));
	}

	lensq() 				{ return this.dot(this as vector<E>); }
	len() 					{ return Math.sqrt(this.lensq()); }
	mag()					{ return this.len(); }
	selfScale(b: number) 	{ const v = this.asVec(); for (const k of this.keys()) v[k] *= b; }
	selfMul(b: vector<E>) 	{ const v = this.asVec(); for (const k of this.keys()) v[k] *= b[k]; }
	selfAdd(b: vector<E>) 	{ const v = this.asVec(); for (const k of this.keys()) v[k] += b[k]; }
	selfSub(b: vector<E>) 	{ const v = this.asVec(); for (const k of this.keys()) v[k] -= b[k]; }
	clamp(min: vector<E>, max: vector<E>) 	{ return this.max(min).min(max); }
	extent()				{ return new extentV(this as vector<E>, this as vector<E>); }
	cross(b: vector<E>): crossResult<vector<E>, number> {
		switch (this.keys().length) {
			case 2:	return _cross2(this._values, b._values) as crossResult<vector<E>, number>;
			case 3:	return this.create(..._cross3(this._values, b._values)) as crossResult<vector<E>, number>;
			default: throw new Error('cross product needs 2 or 3 dimensions');
		}
	}
	extend(b: number)		{ return vector(nextKeys(this.keys()), ...this._values, b)}
	toString() 				{ return '('+this._values.join(', ')+')'; }
	[Symbol.for("debug.description")]() { return this.toString(); }
}

export class vecImp<E extends string> extends vecBase<E> {
	constructor(v: vec<number, E>) {
		super();
		Object.assign(this, v);
	}
	create(...args: number[]): vector<E> {
		const _ctor = this.constructor as new (v: vec<number, E>) => vector<E>;
  		return new _ctor(Object.fromEntries(Object.keys(this).map((k, i) => [k, args[i]])) as vec<number, E>);
	}
}

// Fixed-size vectors set their fields directly: construction via Object.assign is ~16x slower in hot loops.
// Their methods use `new _floatN` since the factory's extra call level defeats V8's allocation elimination (~2.5x), and compute
// lensq/len directly rather than through dot: through the inherited chain, code using len() ran ~6x slower in about half of runs.
function vecClass<S>() {
	return vecBase as unknown as new () => S;
}

//-----------------------------------------------------------------------------
// general vector type over T
//-----------------------------------------------------------------------------

export type vscalar<C extends vscalar<C, S>, S=number> = scalar<C, S> & hasop<'sqrt'|'recip'>;

export function vectorT<T extends vscalar<T>, E extends string>(e: readonly E[], ...v: T[]) {
	return (new vecImpT<T, E>(vec(e, ...v))) as vector<E, T>;
}

function _cross2T<T extends arithmeticOps<T>>(a: T[], b: T[]): T {
	return a[0].mul(b[1]).sub(a[1].mul(b[0]));
}
function _cross3T<T extends arithmeticOps<T>>(a: T[], b: T[]): T[] {
	return [
		a[1].mul(b[2]).sub(a[2].mul(b[1])),
		a[2].mul(b[0]).sub(a[0].mul(b[2])),
		a[0].mul(b[1]).sub(a[1].mul(b[0])),
	];
}

export class vecImpT<T extends vscalar<T>, E extends string> implements vops<vector<E, T>, T> {
	constructor(v: vec<T, E>) {
		Object.assign(this, v);
	}
	private keys()		{ return Object.keys(this) as E[]; }
	private entries()	{ return Object.entries(this) as [E, T][]; }
	private asVec()		{ return this as vec<T, E>; }

	create(...args: T[]): vector<E, T> {
		const _ctor = this.constructor as new (v: vec<T, E>) => vector<E, T>;
  		return new _ctor(Object.fromEntries(Object.keys(this).map((k, i) => [k, args[i]])) as vec<T, E>);
	}

	get _values() : T[]		{ return Object.values(this) as T[]; }
	dup() 					{ return this.create(...this._values); }
	neg() 					{ return this.create(...this._values.map(x => x.neg())); }
	abs() 					{ return this.create(...this._values.map(x => x.abs())); }
	scale(b: T) 			{ return this.create(...this._values.map(x => x.mul(b))); }
	mul(b: vector<E, T>) 	{ return this.create(...this.entries().map(([k, v]) => v.mul(b[k]))); }
	div(b: vector<E, T>) 	{ return this.create(...this.entries().map(([k, v]) => v.div(b[k]))); }
	add(b: vector<E, T>) 	{ return this.create(...this.entries().map(([k, v]) => v.add(b[k]))); }
	sub(b: vector<E, T>) 	{ return this.create(...this.entries().map(([k, v]) => v.sub(b[k]))); }
	min(b: vector<E, T>) 	{ return this.create(...this.entries().map(([k, v]) => (v.lt(b[k]) ? v : b[k]))); }
	max(b: vector<E, T>) 	{ return this.create(...this.entries().map(([k, v]) => (v.lt(b[k]) ? b[k] : v))); }
	eq(b: vector<E, T>) 	{ return this.entries().every(([k, v]) => v.eq(b[k])); }
	dot(b: vector<E, T>) 	{ return this.entries().reduce((acc, [k, v]) => acc.add(v.mul(b[k])), this._values[0].from(0)); }
	perp() 					{
		const comps = this._values;
		const i = comps.reduce((minI, c, k) => c.abs().lt(comps[minI].abs()) ? k : minI, 0);
		const x = comps[i].div(this.lensq());
		const zero = x.from(0), one = x.from(1);
		return this.create(...comps.map((c, j) => (j === i ? one : zero).sub(x.mul(c))));
	}

	lensq() 				{ return this.dot(this as vector<E, T>); }
	len() 					{ return this.lensq().sqrt(); }
	mag()					{ return this.len().mag(); }
	selfScale(b: T) 		{ const v = this.asVec(); for (const k of this.keys()) v[k] = v[k].mul(b); }
	selfMul(b: vector<E, T>) { const v = this.asVec(); for (const k of this.keys()) v[k] = v[k].mul(b[k]); }
	selfAdd(b: vector<E, T>) { const v = this.asVec(); for (const k of this.keys()) v[k] = v[k].add(b[k]); }
	selfSub(b: vector<E, T>) { const v = this.asVec(); for (const k of this.keys()) v[k] = v[k].sub(b[k]); }

	clamp(min: vector<E, T>, max: vector<E, T>) 	{ return this.max(min).min(max); }
	extent()				{ return new extentV(this as vector<E, T>, this as vector<E, T>); }

	cross(b: vector<E, T>): crossResult<vector<E, T>, T> {
		switch (this.keys().length) {
			case 2:	return _cross2T(this._values, b._values) as crossResult<vector<E, T>, T>;
			case 3: return this.create(..._cross3T(this._values, b._values)) as crossResult<vector<E, T>, T>;
			default: throw new Error('cross product needs 2 or 3 dimensions');
		}
	}

	extend(b: T)			{ return vectorT(nextKeys(this.keys()), ...this._values, b)}
	toString() 				{ return '('+this._values.join(', ')+')'; }
	[Symbol.for("debug.description")]() { return this.toString(); }
}
/*
export function vecClassT<T extends vscalar<T>, E extends string, S>() {
	return vecImpT<T, E> as unknown as new (v: vec<T, E>) => S;
}
*/
//-----------------------------------------------------------------------------
// floatN -- Numeric vector of arbitrary length with basic vector operations
//-----------------------------------------------------------------------------

export class floatN extends Array<number> implements vops<floatN, number> {
	constructor(...args: number[]) {
		if (args.length === 1) {
			super();
			this.push(args[0]);
		} else {
			super(...args);
		}
	}
	create(...args: number[]): floatN {
		return new floatN(...args);
	}
	get _values(): number[] { return this; }

	static from<T extends Iterable<number> | ArrayLike<number>>(input: T, mapFn?: (v: number, i: number) => number, thisArg?: any): floatN {
		const a = Array.from(input as any, mapFn as any, thisArg);
		Object.setPrototypeOf(a, floatN.prototype);
		return a as floatN;
	}
	static zeros(n: number) {
		return new floatN(...Array(n).fill(0));
	}
	static fromArray(v: number[]) {
		return new floatN(...v);
	}
	static fromVec(v: vec<number, string>) {
		return this.fromArray(Object.values(v));
	}

	dup() 					{ return floatN.fromArray(this); }
	neg() 					{ return floatN.fromArray(this.map(x => -x)); }
	abs() 					{ return floatN.fromArray(this.map(x => Math.abs(x))); }
	scale(b: number) 		{ return floatN.fromArray(this.map(x => x * b)); }
	mul(b: floatN) 			{ return floatN.fromArray(this.map((x, i) => x * b[i])); }
	div(b: floatN) 			{ return floatN.fromArray(this.map((x, i) => x / b[i])); }
	add(b: floatN) 			{ return floatN.fromArray(this.map((x, i) => x + b[i])); }
	sub(b: floatN) 			{ return floatN.fromArray(this.map((x, i) => x - b[i])); }
	min(b: floatN) 			{ return floatN.fromArray(this.map((x, i) => Math.min(x, b[i]))); }
	max(b: floatN) 			{ return floatN.fromArray(this.map((x, i) => Math.max(x, b[i]))); }
	eq(b: floatN) 			{ return this.length === b.length && this.every((v, i) => v === b[i]); }
	dot(b: floatN) 			{ return this.reduce((acc, v, i) => acc + v * b[i], 0); }
	perp() 					{
		const i = this.reduce((minI, c, k) => Math.abs(c) < Math.abs(this[minI]) ? k : minI, 0);
		const x = this[i] / this.lensq();
		return this.create(...this.map((c, j) => (j === i ? 1 : 0) - x * c));
	}

	lensq() 				{ return this.dot(this); }
	len() 					{ return Math.sqrt(this.lensq()); }
	mag()					{ return this.len(); }
	selfScale(b: number) 	{ for (const i in this) this[i] *= b; }
	selfMul(b: floatN) 		{ for (const i in this) this[i] *= b[i]; }
	selfAdd(b: floatN) 		{ for (const i in this) this[i] += b[i]; }
	selfSub(b: floatN) 		{ for (const i in this) this[i] -= b[i]; }
	clamp(min: floatN, max: floatN) 	{ return this.max(min).min(max); }
	extent()				{ return new extentV<floatN>(this, this); }
	cross(b: floatN): number {
		if (this.length !== 2 || b.length !== 2)
			throw new Error('cross product needs 2D vectors');
		return _cross2(this, b);
	}
	extend(b: number)		{ return floatN.fromArray(this._values.concat(b))}

	toString() 				{ return '('+this.join(', ')+')'; }
	[Symbol.for("debug.description")]() { return this.toString(); }
}

//-----------------------------------------------------------------------------
// Modified Gram-Schmidt. Returns Q (array of floatNs) and R (numeric m x m upper-triangular)
//-----------------------------------------------------------------------------
/*
function QR(cols: floatN[]) {
	const n = cols.length;
	const Q: floatN[] = [];
	const R = cols.map((v, j) => {
		const Rj: number[] = [];
		for (let i = 0; i < j; ++i) {
			const rij = Q[i].dot(v);
			Rj[i] = rij;
			v.selfSub(Q[i].scale(rij));
		}
		const norm = v.len();
		Rj[j] = norm;
		Q[j] = norm ? v.scale(1 / norm) : floatN.zeros(n);
		return floatN.fromArray(Rj);
	});
	return { Q, R };
}
*/
//-----------------------------------------------------------------------------
// Matrix operations
//-----------------------------------------------------------------------------

export type ColumnType<E extends string, S = any> = vops<ColumnType<E, S>, S> & vec<S, E>;
type ifSame<A, B, T, F> = [A] extends [B] ? [B] extends [A] ? T : F : F;
type matmulResult<M2, C extends vops<C>, R extends string, This> = ifSame<vecKeys<M2, ColumnType<R>>, R, This, mat<C, vecKeys<M2, ColumnType<R>>>>;

export interface matOps<C extends vops<C, any>, R extends string, S = scalarOf<C>> {
	create(...cols: C[]):			this;
	columns():						C[];
	inverse():						this;
	det():							S;
	scale(s: S):					this;
	add(b: mat<C, R>):				this;
	eq(b: mat<C, R>):				boolean;
	mul(v: vec<S, R>):				C;
	mul0(v: vec<S, string>, col: string):	C;
	matmul<M2 extends vec<ColumnType<R>, any>>(m: M2): matmulResult<M2, C, R, this>;
	div(b: mat<C, R>):				this;
	trace():						S;
	characteristic():				S[];
	flat():							S[];
}

export type mat<C extends vops<C, any>, R extends string> = matOps<C, R> & vec<C, R>;

class matImp<C extends vops<C>, R extends string> {
	declare x: C;
	create(...cols: C[]): this {
		const _ctor = this.constructor as new () => this;
		return Object.assign(new _ctor(), Object.fromEntries(Object.keys(this).map((k, i) => [k, cols[i]])));
	}
	columns(): C[] {
		return Object.values(this) as C[];
	}
	flat(): scalarOf<C>[] {
		return this.columns().flatMap(c => c._values);
	}
	scale(s: scalarOf<C>): this {
		return this.create(...this.columns().map(c => c.scale(s)));
	}
	add(b: mat<C, R>): this {
		const m1	= this as {[K in R]: C};
		return this.create(...(Object.keys(m1) as R[]).map(k => m1[k].add(b[k])));
	}
	eq(b: mat<C, R>) {
		const m1	= this as {[K in R]: C};
		return (Object.keys(m1) as R[]).every(k => m1[k].eq(b[k]));
	}
	mul(v: vec<scalarOf<C>, R>): C {
		const m1	= this as {[K in R]: C};
		return (Object.keys(m1) as R[]).map(k => m1[k].scale(v[k])).reduce((a, b) => a.add(b));
	}
	mul0(v: vec<scalarOf<C>, string>, col: string): C {
		const m1	= this as {[K in R]: C};
		const r		= this.x.scale(0);
		for (const k in m1)
			r.selfAdd(m1[k].scale(v[k] ?? (k == col ? 1 : 0)));
		return r;
	}
	// keeps this class when the product has the same columns, as matmulResult states
	matmul<M2 extends vec<ColumnType<R>, any>>(m: M2): matmulResult<M2, C, R, this> {
		const mkeys	= Object.keys(m) as (keyof M2 & string)[];
		const keys	= Object.keys(this);
		const cols	= mkeys.map(k => this.mul(m[k] as vec<scalarOf<C>, R>));
		return (mkeys.length === keys.length && keys.every((k, i) => k === mkeys[i])
			? this.create(...cols)
			: mat(Object.fromEntries(mkeys.map((k, i) => [k, cols[i]])))
		) as matmulResult<M2, C, R, this>;
	}
	div(b: mat<C, R>) {
		const res	= tempMatN(this.columns().map(col => col._values)).div(tempMatN(b.columns().map(col => col._values)));
		if (!res)
			throw new Error("not invertible");
		return this.create(...res.c.map(c => this.x.create(...c)));
	}

	toString()							{ return '('+this.columns().join(', ')+')'; }
	[Symbol.for("debug.description")]() { return this.toString(); }
}

class matImpN<C extends vops<C, number>, R extends string> extends matImp<C,R> implements matOps<C, R> {
	inverse(): this {
		const inv	= tempMatN(this.columns().map(col => col._values)).inverse();
		if (!inv)
			throw new Error("not invertible");
		return this.create(...inv.c.map(c => this.x.create(...c)));
	}
	det(): scalarOf<C> {
		return tempMatN(this.columns().map(col => col._values)).det() as scalarOf<C>;
	}
	trace(): scalarOf<C> {
		let trace = 0;
		for (const k of Object.keys(this))
			trace += (this as any)[k][k];
		return trace as scalarOf<C>;
	}
	characteristic() {
		return tempMatN(this.columns().map(col => col._values)).characteristic() as scalarOf<C>[];
	}
}

class matImpT<C extends vops<C, T>, R extends string, T extends vscalar<T> = any> extends matImp<C,R> implements matOps<C, R> {
	inverse(): this {
		const inv	= tempMatT(this.columns().map(col => col._values)).inverse();
		if (!inv)
			throw new Error("not invertible");
		return this.create(...inv.c.map(c => this.x.create(...c)));
	}
	det(): scalarOf<C> {
		return tempMatT(this.columns().map(col => col._values)).det() as scalarOf<C>;
	}
	trace(): scalarOf<C> {
		let trace = this.x._values[0].from(0);
		for (const k of Object.keys(this))
			trace = trace.add((this as any)[k][k]);
		return trace as scalarOf<C>;
	}
	characteristic() {
		return tempMatT(this.columns().map(col => col._values)).characteristic() as scalarOf<C>[];
	}
}

//-----------------------------------------------------------------------------
// Generic matrix functions
//-----------------------------------------------------------------------------

// Base for fixed-size matrices, whose constructors take the columns positionally
class matImpFixed<C extends vops<C, number>, R extends string> extends matImpN<C, R> {
	create(...cols: C[]): this {
		const _ctor = this.constructor as new (...cols: C[]) => this;
		return new _ctor(...cols);
	}
}

export function matClass<C extends vops<C>, R extends string>() {
	return matImpFixed as unknown as new () => mat<C, R>;
}

// create a matrix
export function mat<C extends vops<C>, R extends string>(m: vec<C, R>): mat<C, R> {
	return typeof (Object.values(m)[0] as C)._values[0] === 'number'
		? Object.assign(new matImpN<C, R>(), m)
		: Object.assign(new matImpT<C, R>(), m);
}

// Generic matrix multiply
export function matmul<C extends vops<C>, R extends string, M2 extends vec<ColumnType<R>, any>>(a: matOps<C, R>, b: M2) {
	return a.matmul(b);
}

// Generic matrix multiply with default for missing columns/rows
export function matmulExt<C1 extends vops<C1>, R1 extends string, R2 extends string>(a: matOps<C1, R1>, b: vec<any, R2>): mat<C1, R1|R2> {
	const out: vec<C1, string> = {};
	const m1	= a as {[K in R2]: C1};
	const m2	= b as {[K in R2]: vec<scalarOf<C1>, string>};

	for (const k in m1)
		out[k] = k in m2 ? a.mul0(m2[k], k) : m1[k];

	for (const k in m1) {
		if (!(k in out))
			out[k] = m1[k];
	}

	return Object.assign(new matImpN<C1, string>(), out) as mat<C1, R1|R2>;
}

export function mulExt<C extends vops<C>, R extends string>(a: matOps<C, R>, v: vec<any, string>): C {
	const m1 = a as {[K in R]: C};
	let r: C | undefined;
	let k: R | undefined;
	for (const k1 in m1) {
		if (k) {
			if (k in v) {
				const r0 = m1[k].scale(v[k]);
				if (r)
					r.selfAdd(r0);
				else
					r = r0;
			}
		}
		k = k1;
	}
	const r0 = (k!) in v ? m1[k!].scale(v[k!]) : m1[k!];
	if (r)
		r.selfAdd(r0);
	else
		r = r0;
	return r;
}

//-----------------------------------------------------------------------------
// general vector extent
//-----------------------------------------------------------------------------

export class extentV<C extends vops<C>> implements extentI<C> {
//	static fromCentreHalf<C extends vops<C>>(centre: C, half: C)		{ return new extentV<C>(centre.sub(half), centre.add(half)); }
//	static fromCentreExtent<C extends vops<C>>(centre: C, size: C)	{ return extentV.fromCentreHalf(centre, size.scale(0.5)); }
//	static fromSize<C extends vops<C>>(origin: C, size: C) 			{ return new extentV<C>(origin, origin.add(size)); }
//	static from<C extends vops<C>, U extends Iterable<C>>(items: U)		{ return (new extentV<C>).addFrom(items); }

	constructor(public min: C, public max: C) {
	}
	create(min: C, max: C): this 	{ return new (this.constructor as new (min: C, max: C) => this)(min, max); }
	ordered(a: C, b: C): this 		{ return this.create(a.min(b), a.max(b)); }
	add(p: C) {
		this.min = this.min.min(p);
		this.max = this.max.max(p);
	}
	combine(b: extentV<C>) {
		this.min = this.min.min(b.min);
		this.max = this.max.max(b.max);
	}

	size() 							{ return this.max.sub(this.min); }
	centre() 						{ return mid(this.min, this.max); }
	clamp(p: C) 					{ return p.min(this.max).max(this.min); }
//	at(p: C) 						{ return this.min.add(this.size().mul(p)); }

	empty() 						{ return this.min.min(this.max).eq(this.max); }
	encompasses(b: extentV<C>) 		{ return this.min.min(b.min).eq(this.min) && this.max.max(b.max).eq(this.max); }
	overlaps(b: extentV<C>) 		{ return this.min.min(b.max).eq(this.min) && this.max.max(b.min).eq(this.max); }
	contains(p: C) 					{ return this.min.min(p).eq(this.min) && this.max.max(p).eq(this.max); }

	grow(p: C)						{ return this.create(this.min.sub(p), this.max.add(p)); }
	union(b: extentV<C>)			{ return this.create(this.min.min(b.min), this.max.max(b.max)); }
	intersect(b: extentV<C>)		{ return this.create(this.min.max(b.min), this.max.min(b.max)); }
	translate(v: C)					{ return this.create(this.min.add(v), this.max.add(v)); }
	scale(k: number)				{ return this.ordered(this.min.scale(k), this.max.scale(k)); }

	addFrom(items: Iterable<C>) {
		for (const i of items)
			this.add(i);
		return this;
	}
	combineFrom(items: Iterable<extentV<C>>) {
		for (const i of items)
			this.combine(i);
		return this;
	}
}

export type extentOf<C> = C extends {extent(): infer X} ? X : never;

export function extent<C extends vops<C>>(items: Iterable<C>): extentOf<C> {
	const [first] = items;
	// while C is generic TS cannot see that C's extent() gives extentOf<C>
	return first.extent().addFrom(items) as extentOf<C>;
}

export function combine<C extends vops<C>>(items: Iterable<extentV<C>>): extentOf<C> | undefined {
	const [first] = items;
	// while C is generic TS cannot see that C's extent() gives extentOf<C>
	return first?.create(first.min, first.max).combineFrom(items) as extentOf<C>;
}

//-----------------------------------------------------------------------------
// general vector functions
//-----------------------------------------------------------------------------

export function mid<C extends groupOps<C>>(a: C, b: C) {
	return a.add(b).scale(0.5);
}

export function normalise<T extends hasop<'recip'> | number, C extends vops<C, T>>(a: C) {
	const len = a.len();
	return a.scale(typeof len === 'number' ? 1 / len : len.recip());
}

export function project<C extends vops<C>>(a: C, b: C) {
	return b.scale(a.dot(b) / b.lensq());
}

export function reflect<C extends vops<C>>(a: C, b: C) {
	return project(a, b).scale(2).sub(a);
}

export function lerp<C extends groupOps<C>>(a: C, b: C, t: number) {
	return a.add(b.sub(a).scale(t));
}

// Relative to the longer vector, not per component, so components that should be zero compare sensibly
export function approx_equal<C extends vops<C>>(a: C, b: C, tol = 1e-9) {
	return +a.sub(b).mag() <= tol * Math.max(+a.mag(), +b.mag());
}

export function safeNormalise<C extends vops<C>>(a: C) : C | undefined;
export function safeNormalise<C extends vops<C>>(a: C, def: C) : C;
export function safeNormalise<C extends vops<C>>(a: C, def?: C) {
	const d = a.len();
	if (typeof d === 'number')
		return d ? a.scale(1 / d) : def;
	return d.sign() ? a.scale(d.recip()) : def;
}

//-----------------------------------------------------------------------------
// 2D
//-----------------------------------------------------------------------------

export interface float2 extends vec<number, E2>, swiz2<float2, E2>, vops<float2> {
	cross(b: float2): number;
	atan2(): number;
	extent(): float2.extent;
	extend(b?: number): float3;
}

class _float2 extends vecClass<float2>() {
	constructor(x: number, y: number)	{ super(); this.x = x; this.y = y; }
	create(x: number, y: number) 		{ return new _float2(x, y); }
	get _values()		{ return [this.x, this.y]; }
	extent()			{ return new extent2(this, this); }
	extend(z = 0)		{ return float3(this.x, this.y, z); }
	dup() 				{ return new _float2(this.x, this.y); }
	neg() 				{ return new _float2(-this.x, -this.y); }
	abs() 				{ return new _float2(Math.abs(this.x), Math.abs(this.y)); }
	scale(b: number) 	{ return new _float2(this.x * b, this.y * b); }
	mul(b: float2) 		{ return new _float2(this.x * b.x, this.y * b.y); }
	div(b: float2) 		{ return new _float2(this.x / b.x, this.y / b.y); }
	add(b: float2) 		{ return new _float2(this.x + b.x, this.y + b.y); }
	sub(b: float2) 		{ return new _float2(this.x - b.x, this.y - b.y); }
	min(b: float2) 		{ return new _float2(Math.min(this.x, b.x), Math.min(this.y, b.y)); }
	max(b: float2) 		{ return new _float2(Math.max(this.x, b.x), Math.max(this.y, b.y)); }
	eq(b: float2) 		{ return this.x === b.x && this.y === b.y; }
	dot(b: float2) 		{ return this.x * b.x + this.y * b.y; }
	lensq()				{ return this.x * this.x + this.y * this.y; }
	len()				{ return Math.sqrt(this.x * this.x + this.y * this.y); }
	perp() 				{ return new _float2(-this.y, this.x); }
	cross(b: float2) 	{ return this.x * b.y - this.y * b.x; }
	atan2() 			{ return Math.atan2(this.y, this.x); }
}

class extent2 extends extentV<float2> {
	static fromCentreHalf(centre: float2, half: float2)		{ return new extent2(centre.sub(half), centre.add(half)); }
	static fromCentreExtent(centre: float2, size: float2)	{ return extent2.fromCentreHalf(centre, size.scale(0.5)); }
	static fromSize(origin: float2, size: float2) 			{ return new extent2(origin, origin.add(size)); }
	static from<U extends Iterable<float2>>(items: U)		{ return (new extent2).addFrom(items); }

	constructor(
		min = float2(Infinity, Infinity),
		max = float2(-Infinity, -Infinity),
	) {
		super(min, max);
	}
	// (the 2D extents are made directly, which is faster than by the constructor of whatever this is, and a subclass with other
	// constructor arguments or extra state, as a selection has, gets a plain extent of what is made from it)
	override create(min: float2, max: float2): this {
		return new extent2(min, max) as this;
	}
	// within tol of each other
	overlaps(b: extentV<float2>, tol = 0) {
		return this.min.x <= b.max.x + tol && this.max.x >= b.min.x - tol && this.min.y <= b.max.y + tol && this.max.y >= b.min.y - tol;
	}
	encompasses(b: extent2) {
		return this.min.x <= b.min.x && this.max.x >= b.max.x && this.min.y <= b.min.y && this.max.y >= b.max.y;
	}
	// (the far edges are not in it, so that the pixels of a box, or boxes side by side, have each point in one)
	contains(b: float2) {
		return this.min.x <= b.x && b.x < this.max.x && this.min.y <= b.y && b.y < this.max.y;
	}
	// with its far edges, which contains leaves out
	includes(b: float2) {
		return this.min.x <= b.x && b.x <= this.max.x && this.min.y <= b.y && b.y <= this.max.y;
	}
	// the corners, going round: top left, top right, bottom right, bottom left (y down)
	corners() {
		return [this.min, float2(this.max.x, this.min.y), this.max, float2(this.min.x, this.max.y)];
	}
}

export const float2 = Object.assign(
	function(x: number, y: number) {
		return new _float2(x, y) as float2;
	}, {
	// statics
	load(i: Iterable<number>)	{ const [x, y] = i; return float2(x, y); },
	broadcast(x: number) 	{ return float2(x, x); },
	zero()					{ return float2.broadcast(0); },
	cossin(angle: number)	{ return float2(Math.cos(angle), Math.sin(angle)); },
	translate(z: float2)	{ return float2x3(float2(1, 0), float2(0, 1), z); },
	scale(s: {x: number, y: number}|number) {
		if (typeof s === 'number')
			s = float2.broadcast(s);
		return float2x2(float2(s.x, 0), float2(0, s.y));
	},
	rotate(t: number) {
		const s = Math.sin(t);
		const c = Math.cos(t);
		return float2x2(float2(c, s), float2(-s, c));
	},
	extent: extent2
});
Object.defineProperties(_float2.prototype, Object.fromEntries(make_swizzles2(E2, float2)));
float2.prototype = _float2.prototype;
export namespace float2 {
	export type extent = extent2;
}

export function sincos_half(sc: float2) {
	return float2(Math.sqrt(0.5 * (1 + sc.x)), (sc.y < 0 ? -1 : 1) * Math.sqrt(0.5 * (1 - sc.x)));
}

// returns point on unit circle where |M.v| is largest
export function max_circle_point(m: float2x2) {
	const d = m.x.dot(m.y);
	return d
		? sincos_half(normalise(float2(m.x.x * m.x.x + m.x.y * m.x.y - m.y.x * m.y.x - m.y.y * m.y.y, d * 2)))
		: float2(1, 0);
}


// float2x2
export type float2x2 = mat<float2, E2> & {
	mulPos(v: vec<number, E2>): float2;
	to3x3()	: float3x3;
};
class _float2x2 extends matClass<float2, E2>() {
	constructor(x: float2, y: float2)	{ super(); this.x = x; this.y = y; }
	mul(v: vec<number, E2>)	{ return new _float2(this.x.x * v.x + this.y.x * v.y, this.x.y * v.x + this.y.y * v.y); }
	mulPos(v: vec<number, E2>)	{ return this.mul(v); }
	det()				{ return this.x.cross(this.y); }
	inverse(): this		{ const r = 1 / this.det(); return this.create(float2(this.y.y * r, -this.x.y * r), float2(-this.y.x * r, this.x.x * r)); }
	to3x3()				{ return float3x3(this.x.extend(), this.y.extend(), float3(0, 0, 1)); }
}
export const float2x2 = Object.assign(
	function(x: float2, y: float2): float2x2 {
		return new _float2x2(x, y);
	}, {
	// statics
	identity() {
		return float2x2(float2(1,0), float2(0,1));
	},
});
float2x2.prototype = _float2x2.prototype;

// float2x3
export type float2x3 = mat<float2, E3> & {
	mulPos(v: vec<number, E2>): float2;
	mulDir(v: vec<number, E2>): float2;
	mulAffine(this: float2x3, b: float2x3|float2x2): float2x3;
	transformExtent(e: float2.extent): float2.extent;
	to3x3()	: float3x3;
};

class _float2x3 extends matClass<float2, E3>() {
	constructor(x: float2, y: float2, z: float2)	{ super(); this.x = x; this.y = y; this.z = z; }
	mul(v: vec<number, E3>)		{ return lin2x3(this, v.x, v.y, v.z); }
	mulPos(v: vec<number, E2>)	{ return lin2x3(this, v.x, v.y, 1); }
	mulDir(v: vec<number, E2>)	{ return lin2x3(this, v.x, v.y, 0); }
	det()						{ return this.x.cross(this.y); }
	mulAffine(b: float2x3|float2x2): float2x3 { return mulAffine2x3(this, b); }
	inverse(): this {
		const i = float2x2(this.x, this.y).inverse();
		return this.create(i.x, i.y, i.mul(this.z).neg());
	}
	// the box round the image of a box: its centre's image, each half-width spread by the absolute entries of the map
	transformExtent(e: float2.extent): float2.extent {
		const c = this.mulPos(e.centre()), h = e.size().scale(0.5);
		return float2.extent.fromCentreHalf(c, this.x.abs().scale(h.x).add(this.y.abs().scale(h.y)));
	}
	to3x3()		{ return float3x3(this.x.extend(), this.y.extend(), this.z.extend(1)); }
}
export const float2x3 = Object.assign(
	function(x: float2, y: float2, z: float2): float2x3 {
		return new _float2x3(x, y, z);
	}, {
	// statics
	identity() { return float2x3(float2(1,0), float2(0,1), float2(0,0)); },
	toBox(r: float2.extent): float2x3 {
		const e = r.size();
		return float2x3(float2(e.x, 0), float2(0, e.y), r.min);
	},
});
float2x3.prototype = _float2x3.prototype;

// Single-allocation products: chained scale/add defeats V8's allocation elimination (~4x slower)
function lin2x3(m: vec<float2, E3>, x: number, y: number, z: number) {
	return new _float2(m.x.x * x + m.y.x * y + m.z.x * z, m.x.y * x + m.y.y * y + m.z.y * z);
}
function mulAffine2x3(a: float2x3, b: float2x3|float2x2): float2x3 {
	return float2x3(lin2x3(a, b.x.x, b.x.y, 0), lin2x3(a, b.y.x, b.y.y, 0), 'z' in b ? a.mulPos(b.z) : a.z);
}

//-----------------------------------------------------------------------------
// 3D
//-----------------------------------------------------------------------------

export interface float3 extends vec<number, E3>, swiz3<float3, float2, E3>, vops<float3> {
	cross(b: float3): float3;
	perpUnit(): float3;
	extent(): float3.extent;
	extend(b?: number): float4;
}

class _float3 extends vecClass<float3>() {
	constructor(x: number, y: number, z: number)	{ super(); this.x = x; this.y = y; this.z = z; }
	create(x: number, y: number, z: number) 		{ return new _float3(x, y, z); }
	get _values()		{ return [this.x, this.y, this.z]; }
	extent()			{ return new float3.extent(this, this); }
	extend(w = 0)		{ return float4(this.x, this.y, this.z, w); }
	dup() 				{ return new _float3(this.x, this.y, this.z); }
	neg() 				{ return new _float3(-this.x, -this.y, -this.z); }
	abs() 				{ return new _float3(Math.abs(this.x), Math.abs(this.y), Math.abs(this.z)); }
	scale(b: number) 	{ return new _float3(this.x * b, this.y * b, this.z * b); }
	mul(b: float3) 		{ return new _float3(this.x * b.x, this.y * b.y, this.z * b.z); }
	div(b: float3) 		{ return new _float3(this.x / b.x, this.y / b.y, this.z / b.z); }
	add(b: float3) 		{ return new _float3(this.x + b.x, this.y + b.y, this.z + b.z); }
	sub(b: float3) 		{ return new _float3(this.x - b.x, this.y - b.y, this.z - b.z); }
	min(b: float3) 		{ return new _float3(Math.min(this.x, b.x), Math.min(this.y, b.y), Math.min(this.z, b.z)); }
	max(b: float3) 		{ return new _float3(Math.max(this.x, b.x), Math.max(this.y, b.y), Math.max(this.z, b.z)); }
	eq(b: float3) 		{ return this.x === b.x && this.y === b.y && this.z === b.z; }
	dot(b: float3) 		{ return this.x * b.x + this.y * b.y + this.z * b.z; }
	lensq()				{ return this.x * this.x + this.y * this.y + this.z * this.z; }
	len()				{ return Math.sqrt(this.x * this.x + this.y * this.y + this.z * this.z); }
	perp() 				{ return normalise(this as float3).perpUnit(); }
	cross(b: float3) 	{ return new _float3(this.y * b.z - this.z * b.y, this.z * b.x - this.x * b.z, this.x * b.y - this.y * b.x); }
	perpUnit() 			{
		const s = this.z < 0 ? -1 : 1;
		const a = -this.y / (s + this.z);
		return new _float3(this.x * a, s + this.y * a, -this.y);
	}
}

class extent3 extends extentV<float3> {
	static fromCentreHalf(centre: float3, half: float3)		{ return new extent3(centre.sub(half), centre.add(half)); }
	static fromCentreExtent(centre: float3, size: float3)	{ return extent3.fromCentreHalf(centre, size.scale(0.5)); }
	static fromSize(origin: float3, size: float3)			{ return new extent3(origin, origin.add(size)); }
	static from<U extends Iterable<float3>>(items: U)		{ return (new extent3).addFrom(items); }
	constructor(
		min = float3(Infinity, Infinity, Infinity),
		max = float3(-Infinity, -Infinity, -Infinity),
	) {
		super(min, max);
	}
	// within tol of each other
	overlaps(b: extentV<float3>, tol = 0) {
		return this.min.x <= b.max.x + tol && this.max.x >= b.min.x - tol && this.min.y <= b.max.y + tol && this.max.y >= b.min.y - tol
			&& this.min.z <= b.max.z + tol && this.max.z >= b.min.z - tol;
	}
}

export const float3 = Object.assign(
	function(x: number, y: number, z: number) {
		return new _float3(x, y, z) as float3;
	}, {
	// statics
	load(i: Iterable<number>)	{ const [x, y, z] = i; return float3(x, y, z); },
	broadcast(x: number)		{ return float3(x, x, x); },
//	extend(v: float2, z = 0)	{ return float3(v.x, v.y, z); },
	zero()						{ return float3.broadcast(0); },
	translate(w: float3)		{ return float3x4(float3(1, 0, 0), float3(0, 1, 0), float3(0, 0, 1), w); },
	scale(s: vec<number, E3>|number) {
		if (typeof s === 'number')
			s = float3.broadcast(s);
		return float3x3(float3(s.x, 0, 0), float3(0, s.y, 0), float3(0, 0, s.z));
	},
	rotateX(t: number) {
		const c = Math.cos(t), s = Math.sin(t);
		return float3x3(float3(1, 0, 0), float3(0, c, s), float3(0, -s, c));
	},
	rotateY(t: number) {
		const c = Math.cos(t), s = Math.sin(t);
		return float3x3(float3(c, 0, -s), float3(0, 1, 0), float3(s, 0, c));
	},
	rotateZ(t: number) {
		const c = Math.cos(t), s = Math.sin(t);
		return float3x3(float3(c, s, 0), float3(-s, c, 0), float3(0, 0, 1));
	},
	// rotation by t about unit axis a
	rotate(a: float3, t: number) {
		const c = Math.cos(t), s = Math.sin(t);
		const col = (e: float3, se: float3) => a.scale(a.dot(e) * (1 - c)).add(e.scale(c)).add(se.scale(s));
		return float3x3(col(float3(1, 0, 0), float3(0, a.z, -a.y)), col(float3(0, 1, 0), float3(-a.z, 0, a.x)), col(float3(0, 0, 1), float3(a.y, -a.x, 0)));
	},
	// reflection in the plane through the origin with unit normal n
	mirror(n: float3) {
		return float3x3(float3(1, 0, 0).sub(n.scale(2 * n.x)), float3(0, 1, 0).sub(n.scale(2 * n.y)), float3(0, 0, 1).sub(n.scale(2 * n.z)));
	},
	extent: extent3
});
Object.defineProperties(_float3.prototype, Object.fromEntries(make_swizzles3(E3, float2, float3)));
export namespace float3 {
	export type extent = InstanceType<typeof float3.extent>;
}

// float3x3
export type float3x3 = mat<float3, E3> & {
	transpose(): float3x3;
	adjoint(): float3x3;
	// where a point goes, by this as a homography of the plane (it is carried to a point, and the divide by the third coordinate
	// done); nowhere if it goes behind the horizon (a third coordinate which is not above 0)
	project(p: float2): float3;
	// the extent of the corners of an extent, carried so; nowhere if any of them goes behind the horizon
	transformExtent(e: float2.extent): float2.extent | undefined;
	to3x4(w?: float3): float3x4;
	to4x4(z?: number): float4x4;
};
class _float3x3 extends matClass<float3, E3>() {
	constructor(x: float3, y: float3, z: float3)	{ super(); this.x = x; this.y = y; this.z = z; }
	mul(v: vec<number, E3>)	{
		return new _float3(
			this.x.x * v.x + this.y.x * v.y + this.z.x * v.z,
			this.x.y * v.x + this.y.y * v.y + this.z.y * v.z,
			this.x.z * v.x + this.y.z * v.y + this.z.z * v.z
		);
	}
	det()					{ return this.x.dot(this.y.cross(this.z)); }
	transpose(): this		{ return this.create(float3(this.x.x, this.y.x, this.z.x), float3(this.x.y, this.y.y, this.z.y), float3(this.x.z, this.y.z, this.z.z)); }
	adjoint(): this			{ return this.create(this.y.cross(this.z), this.z.cross(this.x), this.x.cross(this.y)).transpose(); }
	inverse(): this {
		const a = this.adjoint(), r = 1 / this.det();
		return this.create(a.x.scale(r), a.y.scale(r), a.z.scale(r));
	}
	project(p: float2): float3 {
		const q = this.mul(float3(p.x, p.y, 1));
		return float3(q.x / q.z, q.y / q.z, q.z);
	}
	transformExtent(e: float2.extent): float2.extent | undefined {
		const out = new extent2;
		for (const c of e.corners()) {
			const p = this.project(c);
			if (p.z <= 0)
				return undefined;
			out.add(p.xy);
		}
		return out;
	}
	to3x4(w = float3(0,0,0)) {
		return float3x4(this.x, this.y, this.z, w);
	}
	// a homography of a plane as the matrix of (x, y, z, 1): the plane at depth 0, the divisor in w, z left as it is (or `z` times it)
	to4x4(z = 1) {
		return float4x4(float4(this.x.x, this.x.y, 0, this.x.z), float4(this.y.x, this.y.y, 0, this.y.z), float4(0, 0, z, 0), float4(this.z.x, this.z.y, 0, this.z.z));
	}

}
export const float3x3 = Object.assign(
	function(x: float3, y: float3, z: float3): float3x3 {
		return new _float3x3(x, y, z);
	}, {
	// statics
	identity() {
		return float3x3(float3(1,0,0), float3(0,1,0), float3(0,0,1));
	},
	// a move, of the points of a plane
	translate(t: float2) {
		return float3x3(float3(1, 0, 0), float3(0, 1, 0), float3(t.x, t.y, 1));
	},
	// the homography which takes the corners of an extent (top left, top right, bottom right, bottom left) to those of a quadrilateral
	toQuad(q: float2[]): float3x3 {
		// the unit square to the quadrilateral (Heckbert)
		const s = q[0].sub(q[1]).add(q[2]).sub(q[3]);
		if (Math.abs(s.x) < 1e-9 && Math.abs(s.y) < 1e-9) {
			return float2x3(q[1].sub(q[0]), q[3].sub(q[0]), q[0]).to3x3();
		} else {
			//const [{x: x0, y: y0}, {x: x1, y: y1}, {x: x2, y: y2}, {x: x3, y: y3}] = q;
			const d1 = q[1].sub(q[2]), d2 = q[3].sub(q[2]);
			const den = d1.cross(d2);
			const g = s.cross(d2) / den, k = d1.cross(s) / den;
			return float3x3(q[1].scale(1 + g).sub(q[0]).extend(g), q[3].scale(1 + k).sub(q[0]).extend(k), q[0].extend(1));
		}
	},
	boxToQuad(r: float2.extent, q: float2[]): float3x3 {
		return this.toQuad(q).matmul(float2x3.toBox(r).to3x3().inverse());
	},
	basis(dir: float3): float3x3 {
		const z = normalise(dir);
		const s = z.z < 0 ? -1 : 1;
		const a = -1 / (s + z.z);
		const b = z.x * z.y * a;

		return float3x3(
			float3(1 + s * a * z.x * z.x, s * b, -s * z.x),
			float3(b, s + a * z.y * z.y, -z.y),
			z
		);
	}
});
float3x3.prototype = _float3x3.prototype;

// mutates view: keeps x's direction and the x-y plane
export function orthonormalise(view: vec<float3, E3>) {
	view.x = normalise(view.x);
	view.z = normalise(view.x.cross(view.y));
	view.y = normalise(view.z.cross(view.x));
}

// float3x4
export type float3x4 = mat<float3, E4> & {
	mulPos(v: float3): float3;
	mulDir(v: float3): float3;
	mulAffine(this: float3x4, b: float3x4|float3x3): float3x4;
	inverseOrthonormal(): float3x4;
	to4x4(): float4x4;
	transformExtent(e: float3.extent): float3.extent;
}
class _float3x4 extends matClass<float3, E4>() {
	constructor(x: float3, y: float3, z: float3, w: float3)	{ super(); this.x = x; this.y = y; this.z = z; this.w = w; }
	mul(v: vec<number, E4>)	{ return lin3x4(this, v.x, v.y, v.z, v.w); }
	mulPos(v: float3) 		{ return lin3x4(this, v.x, v.y, v.z, 1); }
	mulDir(v: float3) 		{ return lin3x4(this, v.x, v.y, v.z, 0); }
	det()					{ return this.x.dot(this.y.cross(this.z)); }
	mulAffine(b: float3x4|float3x3): float3x4 { return mulAffine3x4(this, b); }
	inverse(): this {
		const i = float3x3(this.x, this.y, this.z).inverse();
		return this.create(i.x, i.y, i.z, i.mul(this.w).neg());
	}
	// The inverse of a transform whose rotation is orthonormal -- a rigid transform, or any transform that has been
	// orthonormalised. The rotation inverts by transposing, which is cheaper and more exact than inverse(), and the
	// translation is turned back by it. The rotation being orthonormal is all that is assumed.
	inverseOrthonormal(): this {
		const x = float3(this.x.x, this.y.x, this.z.x);
		const y = float3(this.x.y, this.y.y, this.z.y);
		const z = float3(this.x.z, this.y.z, this.z.z);
		return this.create(x, y, z, x.scale(this.w.x).add(y.scale(this.w.y)).add(z.scale(this.w.z)).neg());
	}
	to4x4() {
		return float4x4(float4(this.x.x, this.x.y, this.x.z, 0), float4(this.y.x, this.y.y, this.y.z, 0), float4(this.z.x, this.z.y, this.z.z, 0), float4(this.w.x, this.w.y, this.w.z, 1));
	}
	// the box round the image of a box: its centre's image, each half-width spread by the absolute entries of the map
	transformExtent(e: float3.extent): float3.extent {
		const c = this.mulPos(e.centre()), h = e.size().scale(0.5);
		return float3.extent.fromCentreHalf(c, this.x.abs().scale(h.x).add(this.y.abs().scale(h.y)).add(this.z.abs().scale(h.z)));
	}
}
export const float3x4 = Object.assign(
	function(x: float3, y: float3, z: float3, w: float3): float3x4 {
		return new _float3x4(x, y, z, w);
	}, {
	// statics
	identity() { return float3x4(float3(1,0,0), float3(0,1,0), float3(0,0,1), float3(0,0,0)); },
	toBox(r: float3.extent): float3x4 {
		const e = r.size();
		return float3x4(float3(e.x, 0, 0), float3(0, e.y, 0), float3(0, 0, e.z), r.min);
	},
});
float3x4.prototype = _float3x4.prototype;

function lin3x4(m: vec<float3, E4>, x: number, y: number, z: number, w: number) {
	return new _float3(
		m.x.x * x + m.y.x * y + m.z.x * z + m.w.x * w,
		m.x.y * x + m.y.y * y + m.z.y * z + m.w.y * w,
		m.x.z * x + m.y.z * y + m.z.z * z + m.w.z * w
	);
}
function mulAffine3x4(a: float3x4, b: float3x4|float3x3): float3x4 {
	return float3x4(lin3x4(a, b.x.x, b.x.y, b.x.z, 0), lin3x4(a, b.y.x, b.y.y, b.y.z, 0), lin3x4(a, b.z.x, b.z.y, b.z.z, 0), 'w' in b ? a.mulPos(b.w) : a.w);
}

//-----------------------------------------------------------------------------
// 4D
//-----------------------------------------------------------------------------

export interface float4 extends vec<number, E4>, swiz4<float4, float3, float2, E4>, vops<float4> {
	extent(): float4.extent;
}

class _float4 extends vecClass<float4>() {
	constructor(x: number, y: number, z: number, w: number)	{ super(); this.x = x; this.y = y; this.z = z; this.w = w; }
	create(x: number, y: number, z: number, w: number) 		{ return new _float4(x, y, z, w); }
	get _values()											{ return [this.x, this.y, this.z, this.w]; }
	extent(): float4.extent									{ return new float4.extent(this, this); }
	dup() 				{ return new _float4(this.x, this.y, this.z, this.w); }
	neg() 				{ return new _float4(-this.x, -this.y, -this.z, -this.w); }
	abs() 				{ return new _float4(Math.abs(this.x), Math.abs(this.y), Math.abs(this.z), Math.abs(this.w)); }
	scale(b: number) 	{ return new _float4(this.x * b, this.y * b, this.z * b, this.w * b); }
	mul(b: float4) 		{ return new _float4(this.x * b.x, this.y * b.y, this.z * b.z, this.w * b.w); }
	div(b: float4) 		{ return new _float4(this.x / b.x, this.y / b.y, this.z / b.z, this.w / b.w); }
	add(b: float4) 		{ return new _float4(this.x + b.x, this.y + b.y, this.z + b.z, this.w + b.w); }
	sub(b: float4) 		{ return new _float4(this.x - b.x, this.y - b.y, this.z - b.z, this.w - b.w); }
	min(b: float4) 		{ return new _float4(Math.min(this.x, b.x), Math.min(this.y, b.y), Math.min(this.z, b.z), Math.min(this.w, b.w)); }
	max(b: float4) 		{ return new _float4(Math.max(this.x, b.x), Math.max(this.y, b.y), Math.max(this.z, b.z), Math.max(this.w, b.w)); }
	eq(b: float4) 		{ return this.x === b.x && this.y === b.y && this.z === b.z && this.w === b.w; }
	dot(b: float4) 		{ return this.x * b.x + this.y * b.y + this.z * b.z + this.w * b.w; }
	lensq()				{ return this.x * this.x + this.y * this.y + this.z * this.z + this.w * this.w; }
	len()				{ return Math.sqrt(this.x * this.x + this.y * this.y + this.z * this.z + this.w * this.w); }
}

class extent4 extends extentV<float4> {
	constructor(
		min = float4.broadcast(Infinity),
		max = float4.broadcast(-Infinity),
	) {
		super(min, max);
	}
}

export const float4 = Object.assign(
	function(x: number, y: number, z: number, w: number) {
		return new _float4(x, y, z, w) as float4;
	}, {
	// statics
	load(i: Iterable<number>)	{ const [x, y, z, w] = i; return float4(x, y, z, w); },
	broadcast(x: number)		{ return float4(x, x, x, x); },
//	extend(v: float3, w = 0)	{ return float4(v.x, v.y, v.z, w); },
	zero()						{ return this.broadcast(0); },
	scale(s: vec<number, E4>|number) {
		if (typeof s === 'number')
			s = float4.broadcast(s);
		return float4x4(float4(s.x, 0, 0, 0), float4(0, s.y, 0, 0), float4(0, 0, s.z, 0), float4(0, 0, 0, s.w));
	},
	extent: extent4
	
});

Object.defineProperties(_float4.prototype, Object.fromEntries(make_swizzles4(E4, float2, float3, float4)));
export namespace float4 {
	export type extent = InstanceType<typeof float4.extent>;
}

export type float4x4 = mat<float4, E4>;
class _float4x4 extends matClass<float4, E4>() {
	constructor(x: float4, y: float4, z: float4, w: float4)	{ super(); this.x = x; this.y = y; this.z = z; this.w = w; }
	mul(v: vec<number, E4>)	{
		return new _float4(
			this.x.x * v.x + this.y.x * v.y + this.z.x * v.z + this.w.x * v.w,
			this.x.y * v.x + this.y.y * v.y + this.z.y * v.z + this.w.y * v.w,
			this.x.z * v.x + this.y.z * v.y + this.z.z * v.z + this.w.z * v.w,
			this.x.w * v.x + this.y.w * v.y + this.z.w * v.z + this.w.w * v.w
		);
	}
}
export const float4x4 = Object.assign(
	function(x: float4, y: float4, z: float4, w: float4): float4x4 {
		return new _float4x4(x, y, z, w);
	}, {
	// statics
	identity() {
		return float4x4(float4(1,0,0,0), float4(0,1,0,0), float4(0,0,1,0), float4(0,0,0,1));
	},
	// OpenGL-style projection; focal = 1 / tan(fovy / 2)
	perspective(focal: number, aspect: number, near: number, far: number) {
		const nf = 1 / (near - far);
		return float4x4(float4(focal / aspect, 0, 0, 0), float4(0, focal, 0, 0), float4(0, 0, (far + near) * nf, -1), float4(0, 0, 2 * far * near * nf, 0));
	},
	basis(v: float4): float4x4 {
		const nv = safeNormalise(v);
		if (!nv)
			return float4x4.identity();

		// Householder vector
		const usex	= Math.abs(nv.x) < Math.SQRT1_2;
		const uu	= nv.sub(usex ? float4(1,0,0,0) : float4(0,1,0,0));
		const denom = uu.dot(uu);

		// Build H = I - 2 * (uu uu^T) / denom
		function applyH(p: float4) {
			return p.sub(uu.scale(2 * uu.dot(p) / denom));
		}

		// Apply H to standard basis vectors e1,e2,e3 to get orthonormal complement
		return usex ? float4x4(
			applyH(float4(0,1,0,0)),
			applyH(float4(0,0,1,0)),
			applyH(float4(0,0,0,1)),
			nv
		) :	float4x4(
			applyH(float4(1,0,0,0)),
			applyH(float4(0,0,1,0)),
			applyH(float4(0,0,0,1)),
			nv
		);
	}
});
float4x4.prototype = _float4x4.prototype;
