import { Operators, arithmeticOps, scalar, arrayOf, isType, hasop0, hasop, canop, divmodto, Immutable, builtinNumber, type extentI } from './core.js';
import real from './real.js';
import big from './big.js';

//-----------------------------------------------------------------------------
// Generics
//-----------------------------------------------------------------------------

class extentT<T extends hasop<'add'|'sub'|'lt'>> implements extentI<T> {
	static fromTentreExtent<T extends scalar<T>>(centre: T, size: T) {
		const half = size.scale(0.5);
		return new extentT(centre.sub(half), centre.add(half));
	}
	static from<T extends scalar<T>, U extends Iterable<T>>(items: U) {
		let ext;// = new extentT<T>;
		for (const i of items) {
			if (!ext)
				ext = new extentT(i, i);
			else
				ext.add(i);
		}
		return ext;
	}
	constructor(
		public min:T,
		public max:T
	) {}
	create(min: T, max: T) {
		return new (this.constructor as new (min: T, max: T) => this)(min, max);
	}
	add(p: T) {
		this.min = gen.min(this.min, p);
		this.max = gen.max(this.max, p);
	}
	combine(b: extentT<T>) {
		this.min = gen.min(this.min, b.min);
		this.max = gen.max(this.max, b.max);
	}
	size() {
		return this.max.sub(this.min);
	}
	centre() {
		return this.min.add(this.max).scale(0.5);
	}
	clamp(p: T) {
		return gen.min(gen.max(p, this.min), this.max);
	}
	empty() 						{ return gen.lt(this.max, this.min); }
	encompasses(b: extentT<T>) {
		return !b.min.lt(this.min) && !this.max.lt(b.max);
	}
	overlaps(b: extentT<T>) {
		return !b.max.lt(this.min) && !this.max.lt(b.min);
	}
	contains(p: T) {
		return !p.lt(this.min) && !this.max.lt(p);
	}

	grow(p: T)						{ return this.create(this.min.sub(p), this.max.add(p)); }
	union(b: extentT<T>)			{ return this.create(gen.min(this.min, b.min), gen.max(this.max, b.max)); }
	intersect(b: extentT<T>)		{ return this.create(gen.max(this.min, b.min), gen.min(this.max, b.max)); }
	addFrom(items: Iterable<T>) {
		for (const i of items)
			this.add(i);
		return this;
	}

}

export type denominatorOps = hasop<'from'|'recip'|'lt'> & divmodto<any>;

export const gen = {
	zero<T extends canop<'from'>|canop<'sub'>|canop<'scale'>>(a: T): T {
		switch (typeof a) {
			case 'object': return hasop0('from', a) ? a.from(0) : hasop0('scale', a) ? a.scale(0) : hasop0('sub', a) ? a.sub(a) : a;
			case 'bigint': return 0n as T;
			default: return 0 as T;
		}
	},
	from<T extends canop<'from'>>(a: T, n: builtinNumber): T { return typeof a === 'object' ? a.from(n) : n as T; },
	dup<T extends canop<'dup'>>(a: T) 		: T	{ return typeof a === 'object' ? a.dup() : a; },
	neg<T extends canop<'neg'>>(a: T)		: T	{ return typeof a === 'object' ? a.neg() : -a as T; },
	abs<T extends canop<'abs'>>(a: T) 		: T	{ return typeof a === 'object' ? a.abs() : Math.abs(a as number) as T; },
	add<T extends canop<'add'>>(a: T, b: T)	: T	{ return !b ? a : typeof a === 'object' ? a.add(b) : (a as number) + (b as number) as T; },
	sub<T extends canop<'sub'>>(a: T, b: T)	: T	{ return !b ? a : typeof a === 'object' ? a.sub(b) : (a as number) - (b as number) as T; },
	mul<T extends canop<'mul'>>(a: T, b: T)	: T	{ return typeof a === 'object' ? a.mul(b) : (a as number) * (b as number) as T; },
	div<T extends canop<'div'>>(a: T, b: T)	: T	{ return typeof a === 'object' ? a.div(b) : (a as number) / (b as number) as T; },

	sign<T extends canop<'sign'>>(a: T) 		{ return typeof a === 'object' ? a.sign() : a as number; },
	eq<T extends canop<'eq'>>(a: T, b: T)		{ return typeof a === 'object' ? a.eq(b) : a === b; },
	lt<T extends canop<'lt'>>(a: T, b: T)		{ return typeof a === 'object' ? a.lt(b) : a < b; },

	approx<T extends canop<'sub'|'valueOf'>>(a: T, b: T, tol = 1e-8) {
		return Math.abs(typeof a === 'object' ? a.sub(b).valueOf() : (a as number) - (b as number)) < tol;
	},
	approx0<T extends canop<'mag'>|canop<'sign'>>(a: T, tol = 1e-8): boolean {
		return	typeof a === 'number'	? Math.abs(a) < tol
			:	typeof a === 'bigint'	? a === 0n
			:	hasop('sign')(a)		? a.sign() === 0
			:	this.approx0((a as any).mag(), tol);
	},

	rpow<T extends canop<'rpow'>>(a: T, n: number, d: number): T {
		return typeof a === 'object' ? a.rpow(n, d) : Math.pow(a as number, n / d) as T;
	},

	ipow<T extends hasop<'mul'>>(base: T, exp: number, one?: T): T {
		let result = exp & 1 ? base : one;
		for (exp >>= 1; exp; exp >>= 1) {
			base = base.mul(base);
			if (exp & 1)
				result = result ? result.mul(base) : base;
		}
		return result!;
	},
	genipow<T extends canop<'mul'>>(base: T, exp: number, one?: T): T {
		return typeof base === 'object' ? this.ipow(base as any, exp, one) : ((base as number) ** exp) as T;
	},

	copySign<A extends canop<'sign'|'neg'>, B extends canop<'sign'>>(a: A, b: B) {
		return this.negate(a, this.sign(a) < 0 !== this.sign(b) < 0);
	},
	negate<T extends canop<'neg'>>(a: T, b: boolean) {
		return b ? this.neg(a) : a;
	},
	max<T extends hasop<'lt'>>(...values: T[]) : T {
		return values.reduce((a, b) => a.lt(b) ? b : a);
	},
	min<T extends hasop<'lt'>>(...values: T[]) : T {
		return values.reduce((a, b) => a.lt(b) ? a : b);
	},
	genmax<T extends canop<'lt'>>(...values: T[]) : T {
		return arrayOf(values, isType('number')) ? Math.max(...values) as T : this.max(...values as any) as T;
	},
	genmin<T extends canop<'lt'>>(...values: T[]) : T {
		return arrayOf(values, isType('number')) ? Math.min(...values) as T : this.min(...values as any) as T;
	},

	compare<T extends hasop<'lt'>>(a: T, b: T): number {
		return a.lt(b) ? -1 : b.lt(a) ? 1 : 0;
	},

	gcd<T extends builtinNumber | (hasop<'sign'|'abs'|'dup'> & divmodto<any>) | hasop<'sign'|'abs'|'mod'> | hasop<'valueOf'|'from'>>(...values: T[]): T {
		return (values.length === 0				? undefined
			:	typeof values[0] === 'number'	? real.gcd(values as any)
			:	typeof values[0] === 'bigint'	? big.gcd(values as any)
			:	hasop0('divmod', values[0])		? forDivmod(values as any)
			: 	hasop0('mod', values[0])		? forMod(values as any)
			: 	forValueof(values as any)
		) as T;

		function forDivmod<T extends hasop<'sign'|'abs'|'dup'|'divmod', T>>(values: T[]): T {
			let a: T | undefined;
			for (let b of values) {
				b = b.dup();//.abs();
				if (a && a.sign() !== 0) {
					while (b.sign() !== 0) {
						a.divmod(b);
						[a, b] = [b, a];
					}
				} else {
					a = b;
				}
			}
			return a!;
		}
		function forMod<T extends hasop<'sign'|'abs'|'mod', T>>(values: T[]): T {
			let a: T | undefined;
			for (let b of values) {
				//b = b.abs();
				if (a && a.sign() !== 0) {
					while (b.sign() !== 0)
						[a, b] = [b, a.mod(b)];
				} else {
					a = b;
				}
			}
			return a!;
		}
		function forValueof<T extends hasop<'valueOf'|'from', T>>(values: T[]): T {
			return values[0].from(real.gcd(...values.map(Number)));
		}
	},

	extendedGcd<T extends hasop<'dup'|'sub'|'mul'|'scale'|'sign'> & divmodto<any>>(a: T, b: T, one: T) {
		let s0 = one, s = one.scale(0), t0 = s, t = one;
		a = a.dup();
		b = b.dup();
		while (b.sign() !== 0) {
			const q	= a.divmod(b);
			[a, b, s0, t0, s, t] = [b, a, s, t, s0.sub(s.mul(q)), t0.sub(t.mul(q))];
		}
		// x * a + y * b = g
		return { g: a, x: s0, y: t0 };
	},

	inverseMod<T extends hasop<'dup'|'sub'|'mul'|'div'|'sign'> & divmodto<any>>(a: T, b: T, one: T) {
		let t0 = one, t1 = gen.zero(one);
		a = a.dup();
		b = b.dup();
		while (b.sign() !== 0) {
			const q	= a.divmod(b);
			[a, b, t0, t1] = [b, a, t1, t0.sub(t1.mul(q))];
		}
		return t0.div(a);
	},

	lcm<T extends hasop<'divmod'|'sign'|'dup'|'abs'|'scale'>>(...values: T[]) {
		let a: T | undefined;
		for (const b of values)
			a = a ? b.scale(Number(a.divmod(gen.gcd(a, b)))) : b;
		return a!;
	},

	denominator<T extends denominatorOps>(x: T, maxDen: bigint, eps?: T): bigint {
		const one = x.from(1);
		x.divmod(one);
		if (eps && x.lt(eps))
			return 1n;

		let k1 = 1n, k2 = 0n;
		do {
			x = x.recip();
			[k2, k1] = [k1, BigInt(x.divmod(one)) * k1 + k2];
		} while ((!eps || eps.lt(x)) && k1 < maxDen);
		return k1;
	},

	commonDenominator<T extends denominatorOps & hasop<'scale'>>(numbers: T[], maxDen = 1000n, eps?: T) {
		let scale = 1n;
		for (const n of numbers) {
			scale *= gen.denominator(n.scale(Number(scale)), maxDen, eps);
			if (scale > maxDen)
				return 0n;
		}
		return scale;
	},

	rationalApprox<T extends denominatorOps & hasop<'dup'>>(x: Immutable<T>, maxDen: bigint, eps?: T): [bigint, bigint] {
//		const den = this.denominator(x.dup(), maxDen, eps);
//		return [BigInt(x.dup().divmod(x.from(den))), den];
		const one = x.from(1);
		let b = x.dup();
		let h1 = BigInt(b.divmod(one)), h2 = 1n;
		let k1 = 1n, k2 = 0n;

		if (b.sign() < 0) {
			--h1;
			b = b.add(one);
		}

		while (b.sign() !== 0 && k1 < maxDen && (!eps || eps.lt(b.abs()))) {
			b = b.recip();
			const f = BigInt(b.divmod(one));
			[h2, h1, k2, k1] = [h1, h1 * f + h2, k1, k1 * f + k2];
		}
		return [h1, k1];
	},
	
	continuedFractionT<T extends denominatorOps & hasop<'dup'|'sign'|'abs'|'add'>>(x: T, maxTerms = 64, eps?: T): (bigint|number)[] {
		const out: (bigint|number)[] = [];
		const one = x.from(1);

		x = x.dup();
		let a = x.divmod(one);
		if (x.sign() < 0) {
			--a;
			x = x.add(one);
		}
		out.push(a);

		for (let i = 1; i < maxTerms && (x.sign() !== 0 && (eps === undefined || eps.lt(x.abs()))); i++) {
			x = x.recip();
			out.push(x.divmod(one));
		}
		return out;
	},

	modPow<T extends hasop<'mul'> & divmodto<any>>(base: T, exp: number, mod: T): T {
		let result: T | undefined;
		while (exp) {
			base.divmod(mod);
			if (exp & 1) {
				result = result ? result.mul(base) : base;
				result!.divmod(mod);
			}
			base = base.mul(base);
			exp >>= 1;
		}
		return result!;
	},

	OperatorsBase<T extends arithmeticOps<T>>(_con: new (...args: any[]) => T) {
		const con		= _con as any;
		const proto		= con.prototype as Record<string, any>;
		
		const r: Partial<Operators<T>> = {
			func: (name: string, args: T[]) => {
				const staticFn = con[name];
				if (typeof staticFn === 'function')
					return staticFn.apply(con, args as any);

				const protoFn = proto[name];
				if (typeof protoFn === 'function')
					return protoFn.apply(args[0], (args as any).slice(1));

				return undefined;
			}
		};

		// guaranteed by the ops constraint
		r.dup = (a: T) => a.dup();
//		r.neg = (a: T) => a.neg();
		r.scale = (a: T, b: number) => a.scale(b);
		r.add = (a: T, b: T) =>	a.add(b);
		r.sub = (a: T, b: T) => a.sub(b);
		r.mul = (a: T, b: T) =>	a.mul(b);
		r.div = (a: T, b: T) =>	a.div(b);

		// static or prototype 'from'
		if (typeof con.from === 'function')
			r.from = (n: number) => con.from(n);
		else if (typeof proto.from === 'function')
			r.from = (n: number) => proto.from(n);

		// include prototype-backed binary ops only when present
		if ('eq' in proto)
			r.eq = (a: T, b: T) => (a as any).eq(b);
		if ('lt' in proto)
			r.lt = (a: T, b: T) => (a as any).lt(b);
		if ('pow' in proto)
			r.pow = (a: T, b: T) =>	(a as any).pow(b);

		if ('rpow' in proto)
			r.rpow = (a: T, n: number, d: number) => (a as any).rpow(n, d);

		r.ipow = 'ipow' in proto
			? (a: T, b: number) => (a as any).ipow(b)
			: (a: T, b: number) => gen.ipow(a, b);


		return r as unknown as Pick<Operators<T>, (keyof Operators<T> & keyof T) | 'func' | 'ipow'>;
	},

	extent: extentT,
};

//-----------------------------------------------------------------------------
// Generic modulo wrapper factory
//-----------------------------------------------------------------------------

export interface Mod<T> {
	v					: T;
	getMod() 			: T;
	fix(p: T)			: this;
	fixed(p: T)			: this;
	dup() 				: this;
	neg() 				: this;
	scale(n: number) 	: this;
	add(b: Mod<T>)		: this;
	sub(b: Mod<T>)		: this;
	mul(b: Mod<T>)		: this;
	div(b: Mod<T>)		: this;
	recip()	 			: this;
	from(n: number) 	: this;
	ipow(n: number)		: this;
	sign()	 			: number;
	eq(b: Mod<T>)		: boolean;
	toString() 			: string;
}

export type ModFactory<T> = (new (v: T) => Mod<T>) & {
	wrap(p: T): Mod<T>;
};

export function ModFactory<T extends arithmeticOps<any> & hasop<'sign' | 'abs' | 'dup' | 'from' | 'eq'> & divmodto<any>>(r: T): ModFactory<T> {
	class M implements Mod<T> {
		static wrap(p: T) {
			p = p.dup();
			p.divmod(r);
			return new this(p);
		}
		static getMod() 	{ return r; }
		//static _create(p: T){ return new this(p); }

		constructor(public v: T) {}
		getMod() 			{ return r; }
		fixed(p: T): this	{ return new (this.constructor as any)(p); }
		fix(p: T): this		{ p.divmod(r); return new (this.constructor as any)(p); }

		dup() 				{ return this.fix(this.v.dup()); }
		neg()				{ return this.fix(this.v.neg()); }
		scale(n: number)	{ return this.fix(this.v.scale(n)); }
		add(b: M)			{ return this.fix(this.v.add(b.v)); }
		sub(b: M)			{ return this.fix(this.v.sub(b.v)); }
		mul(b: M)			{ return this.fix(this.v.mul(b.v)); }
		div(b: M)			{ return this.mul(b.recip()); }
		recip() {
			//const { g, x } = gen.extendedGcd(this.v, r, r.from(1));
			//return this.fixed(x.div(g));
			const t = gen.inverseMod(this.v, r, r.from(1));
			return this.fixed(t);
		}
		from(n: number) { return this.fix(this.v.from(n)); }
		ipow(n: number): this {
			if (n >= 0)
				return this.fix(gen.modPow(this.v, n, r));
			return this.recip().ipow(-n);
		}
		// comparisons / sign
		sign()		{ return this.v.sign(); }
		eq(b: M)	{ return this.v.eq(b.v); }
		toString()	{ return `${this.v} (mod ${r})`; }
	}
	return M;
}

export default gen;
// eslint-disable-next-line @typescript-eslint/no-namespace
export namespace gen {
	export type extent<T extends arithmeticOps<T> & hasop<'lt'>> = extentT<T>;
}


