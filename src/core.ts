
export type hasProperty<K extends string, S> = { [P in K]: S };
export type builtinNumber = number | bigint;

export function claim(condition: any): asserts condition {}
export function claimType<U>(x: any): asserts x is U {}

export function isInstance<T>(x: any, i: (new (...args: any[]) => T) | ((...args: any[]) => T)): x is T {
	return x instanceof i || x.prototype === i.prototype;
}
export function isInstanceMaker<U>(i: (new (...args: any[]) => U) | ((...args: any[]) => U)) {
	return (x: any): x is U => x instanceof i || (x && x.prototype === i.prototype);
}

export function isType(t: 'object'): (x: any) => x is object;
export function isType(t: 'number'): (x: any) => x is number;
export function isType(t: 'bigint'): (x: any) => x is bigint;
export function isType(t: 'boolean'): (x: any) => x is boolean;
export function isType(type: string) { return (x: any) => typeof x === type; }

export function hasStatic(x: any, f: string) {
	const c = x.constructor;
	if (f in c)
		return c[f] as (...args: any[]) => any;
	return undefined;
}

export function arrayEntry<T>(array: T[]): T | undefined {
	for (const i in array)
		return array[i];
}

export function arrayOf<T, U extends T>(array: T[], g: (x: T) => x is U): array is U[] {
	for (const i in array)
		return g(array[i]);
	return false;
}

// Transform method type to free function type
export type AsFreeFunction<T, K extends keyof T> = T[K] extends (this: infer This, ...args: infer Args) => infer R ? (self: This, ...args: Args) => R : never;

// call super implementation
type MethodType<T, K extends keyof T> = T[K] extends (...args: any) => any ? T[K] : never;
export function super2<T, K extends keyof T>(obj: T, f: K, ...args: Parameters<MethodType<T, K>>) {
	return Object.getPrototypeOf(obj)[f].apply(obj, args) as ReturnType<MethodType<T, K>>;
}

export interface Operators<T> {
	from(n: number): T;
	func(name: string, args: T[]): T | undefined;
	variable(name: string): T | undefined;

	dup(a: T): T;
	neg(a: T): T;
	scale(a: T, b: number):	T;
	add(a: T, b: T): T;
	sub(a: T, b: T): T;
	mul(a: T, b: T): T;
	div(a: T, b: T): T;

	ipow(a: T, n: number): T;
	rpow(a: T, n: number, d: number): T;
	pow(a: T, b: T): T;
	eq(a: T, b: T): any;
	lt(a: T, b: T): any;
}

export function Type<T>(operators: Operators<T>) {
	return class Ops implements arithmeticOps<Ops> {
		constructor(public value: T) {}
		from(n: number): Ops 	{ return new Ops(operators.from(n)); }
		dup(): Ops				{ return new Ops(operators.dup(this.value)); }
		neg(): Ops				{ return new Ops(operators.neg(this.value)); }
		scale(b: number): Ops	{ return new Ops(operators.scale(this.value, b)); }
		add(b: Ops): Ops		{ return new Ops(operators.add(this.value, b.value)); }
		sub(b: Ops): Ops		{ return new Ops(operators.sub(this.value, b.value)); }
		mul(b: Ops): Ops		{ return new Ops(operators.mul(this.value, b.value)); }
		div(b: Ops): Ops 		{ return new Ops(operators.div(this.value, b.value)); }
		mag():		number		{ return typeof this.value === 'number' ? Math.abs(this.value) : 0; }

		// scalar
		abs():		Ops		{ if (hasFree('abs')(operators)) return new Ops(operators.abs(this.value)); return this; };
		sign():		number	{ const z = operators.from(0); return operators.eq(this.value, z) ? 0 : operators.lt(this.value, z) ? -1 : 1; }
		eq(b: Ops):	boolean	{ return operators.eq(this.value, b.value); }
		lt(b: Ops):	boolean	{ return operators.lt(this.value, b.value); }

		//power
		sqrt(): 			Ops	{ return new Ops(operators.rpow(this.value, 1, 2)); }
		recip():			Ops	{ return new Ops(operators.ipow(this.value, -1)); }
		ipow(n: number):	Ops	{ return new Ops(operators.ipow(this.value, n)); }
		rpow(n: number, d: number):	Ops	{ return new Ops(operators.rpow(this.value, n, d)); }
		npow(n: number):	Ops	{ return new Ops(operators.pow(this.value, operators.from(n))); }

		//ext
//		divmod(b: Ops):		builtinNumber;

		toString(): string { return String(this.value); }
		valueOf(): number { return Number(this.value); }	
	};
}

export interface ops<C, S=number> {
	dup():				C;

	// group
	neg(): 				C;
	scale(b: S):		C;
	add(b: C): 			C;
	sub(b: C): 			C;

	// ring
	mul(b: C):			C;
	div(b: C):			C;
	mod(b: C):			C;

	// scalar
	from(n: builtinNumber):	C;
	ipow(n: number):	C;
	abs():				C;
	sign():				number;
	eq(b: C):			boolean;
	lt(b: C):			boolean;
	valueOf():			builtinNumber;

	// roots
	sqrt(): 			C;
	recip():			C;
	rpow(n: number, d: number):	C;
	npow(n: number):	C;
	divmod(this: C, b: C):	builtinNumber;

	// other
	mag():				S | hasop<'valueOf'>;
	min(b: C):			C;
	max(b: C):			C;
}

export interface extentI<C> {
	min: C, max: C;
	create(min: C, max: C):		this;
	add(p: C):					void;
	combine(b: extentI<C>):		void

	size():						C;
	centre():					C;
	clamp(p: C):				C;
//	at?(p: C):					C;

	empty():					boolean;
	encompasses(b: extentI<C>):	boolean;
	overlaps(b: extentI<C>):	boolean;
	contains(p: C):				boolean;

	grow(p: C):					this;
	union(b: extentI<C>):		this;
	intersect(b: extentI<C>):	this;
//	mul?(b: extent<C>):			this;
	addFrom(items: Iterable<C>):this;
}


export type divmodto<T, R = any> = hasProperty<'divmod', (b: T)=>R>
export type Immutable<T> = Omit<T, 'divmod'>;

export type hasop<K extends keyof ops<any>, T = any, S = number> = Pick<ops<T, S>, K>;
export function hasop<K extends keyof ops<any>>(f: K) {
	return <T>(x: T): x is (T & hasop<K, T>) => x && typeof x === 'object' && f in x;
}
export function hasop0<K extends keyof ops<any>, T>(f: K, x: T): x is (T & hasop<K, T>) {
	return f in (x as any);
}

export type canop<K extends keyof ops<any>, T = any, S = number> = builtinNumber | Pick<ops<T, S>, K>;
export function canop<K extends keyof ops<any>>(f: K) {
	return <T>(x: T): x is (T & canop<K, T>) => typeof x === 'number' || typeof x === 'bigint' || f in (x as any);
}

export type hasFree<K extends keyof ops<any>> = {[P in K]: AsFreeFunction<ops<any>, K> };
export function hasFree<K extends keyof ops<any>>(f: K) {
	return (x: object): x is hasFree<K> => f in x;
}

export interface groupOps<C, S=number> extends hasop<'dup'|'neg'|'scale'|'add'|'sub', C, S> {};
export interface arithmeticOps<C, S=number> extends groupOps<C,S>, hasop<'mul'|'div', C, S> {};
export interface scalar<C, S=number> extends arithmeticOps<C, S>, hasop<'from'|'ipow'|'abs'|'sign'|'eq'|'lt'|'valueOf', C, S> {};
export interface powerOps<C, S=number> extends hasop<'sqrt'|'recip'|'rpow'|'npow'|'divmod', C, S> {};
export interface scalarExt<C, S=number> extends scalar<C, S>, powerOps<C, S> {};

export function isScalar(x: arithmeticOps<any>): x is scalar<any> {
	return 'lt' in x;
}
export function isScalarExt(x: arithmeticOps<any>): x is scalarExt<any> {
	return 'rpow' in x && 'divmod' in x;
}

export function asScalarT<T extends hasop<'from'>>(from: T, x: number|T): T {
	if (typeof x === 'number')
		return from.from(x);
	if (x instanceof from.constructor)
		return x;
	return from.from(+x);
}


export function compare<T extends number|bigint|string>(a: T, b: T): number {
	return a < b ? -1 : a > b ? 1 : 0;
}

export function sign<T extends builtinNumber>(a: T): number {
	return a < 0 ? -1 : a > 0 ? 1 : 0;
}

export function* lazySlice<T>(arr: T[], start?: number, end?: number): Generator<T> {
	const len = arr.length;
	start = start === undefined	? 0
		:	start < 0			? Math.max(len + start, 0)
		:	Math.min(start, len);

	end =	end === undefined	? len
		:	end < 0				? Math.max(len + start, 0)
		:	Math.min(end, len);

	for (let i = start; i < end; i++)
		yield arr[i];
}

export function sequence(length: number, from = 0, step = 1) {
	return Array.from({ length }, (_, k) => from + k * step);
}

// Minimal binary heap implementation
export class Heap<T> {
	private data: T[] = [];
	constructor(private compare: (a: T, b: T) => number) {}

	push(item: T) {
		this.data.push(item);
		this._siftUp(this.data.length - 1);
	}
	pop(): T | undefined {
		if (this.data.length === 0)
			return undefined;
		const _top	= this.data[0];
		const _last	= this.data.pop()!;
		if (this.data.length > 0) {
			this.data[0] = _last;
			this._siftDown(0);
		}
		return _top;
	}
	peek(): T | undefined {
		return this.data[0];
	}
	// only efficient if item is near front
	find(value: T, i = 0): number {
		if (i >= this.data.length)
			return -1;

		const comp = this.compare(this.data[i], value);
		if (comp >= 0)
			return comp === 0 ? i : -1;

		return this.find(value, 2 * i + 1) || this.find(value, 2 * i + 2);
	}
	get length() {
		return this.data.length;
	}
	private _siftUp(i: number) {
		while (i > 0) {
			const parent = (i - 1) >> 1;
			if (this.compare(this.data[i], this.data[parent]) >= 0)
				break;
			[this.data[i], this.data[parent]] = [this.data[parent], this.data[i]];
			i = parent;
		}
	}
	private _siftDown(i: number) {
		const n = this.data.length;
		for (;;) {
			const left	= 2 * i + 1, right = left + 1;
			let smallest = i;
			if (left < n && this.compare(this.data[left], this.data[smallest]) < 0)
				smallest = left;
			if (right < n && this.compare(this.data[right], this.data[smallest]) < 0)
				smallest = right;
			if (smallest === i)
				break;
			[this.data[i], this.data[smallest]] = [this.data[smallest], this.data[i]];
			i = smallest;
		}
	}
}
