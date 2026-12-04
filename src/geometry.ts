import type {groupOps, arithmeticOps} from './core.js'
import {vops, float2, normalise, approx_equal, mid, lerp} from './vector.js';
import {type polyType, type coeffOps, Polynomial, refine_roots, legendreTable} from './polynomial.js';
export {delaunay, type Triangulation} from './delaunay.js';

function NewtonRaphson(F: (t: number) => number, F_prime: (t: number) => number, t: number, maxIter = 20, tol = 1e-6) {
	for (let i = 0; i < maxIter; i++) {
		const f			= F(t);
		if (Math.abs(f) < tol)
			break;
		t -= f / F_prime(t);
		//if (Math.abs(delta) < tol)
		//	break;
	}
	return t;
}

/*
function GaussLegendre(t: number, F: (x: number) => number, n: number) {
    const weights = computeWeights(n);
    return weights.reduce((sum, [x, w]) => sum + w * F((t / 2) * (x + 1)), 0) * t / 2;
}
*/

function GaussLegendre(t: number, F: (t: number) => number, weights: [number, number][]) {
	return weights.reduce((sum, i) => sum + i[1] * F((t / 2) * (i[0] + 1)), 0) * t / 2;
}

const weights5 = legendreTable(5);
/*: [number, number][] = [
	[-0.90618,	0.236927],
	[-0.538469,	0.478629],
	[ 0,		0.568889],
	[ 0.538469,	0.478629],
	[ 0.90618,	0.236927]
];
*/
export class plane<T extends vops<T>> {
	static fromVert<T  extends vops<T>>(n: T, p: T) {
		n = normalise(n);
		return new plane(n, n.dot(p));
	}
	protected constructor(public n: T, public d: number) {
	}
	dist(p: T): number {
		return this.n.dot(p) - this.d;
	}
}

export class plane2 extends plane<float2> {
	static fromVerts(p0: float2, p1: float2) {
		return plane.fromVert(p1.sub(p0).perp(), p0);
	}
}

export function colinear<C extends vops<C>>(p1: C, p2: C, epsilon = 1e-9) {
	return p1.dot(p2) > (p1.len() * p2.len()) * (1 - epsilon);
}

//-----------------------------------------------------------------------------
//	shape
//-----------------------------------------------------------------------------

type normed<T> = T & {len(): number};

export interface curve<T extends groupOps<T>> {
	evaluate(t: number): T;
	tangent(t: number): T;
	evaluateWithDir(t: number) : {pos: T, dir: T};
}
export interface measured {
	lengthTo(t: number): number;
}
// a generic class can't implement this alias (TS2422): it implements curve<T>, measured instead
export type shape<T extends groupOps<T>> = curve<T> & (T extends normed<T> ? measured : unknown);

/*
export class offsetShape0<T extends ops<T>, S extends shape<T>> implements shape<T> {
	offset: number;
	scale:	number;
	constructor(private shape: S, offset0: number, offset1: number) {
		this.offset	= offset0;
		this.scale	= offset1 - offset0;
	}
	getT(t: number)				{ return t * this.scale + this.offset; }
	evaluate(t: number)			{ return this.shape.evaluate(this.getT(t)); }
	tangent(t: number)			{ return this.shape.tangent(this.getT(t)).mul(this.scale); }
	evaluateWithDir(t: number)	{
		const result = this.shape.evaluateWithDir(this.getT(t));
		return {pos: result.pos, dir: result.dir.mul(this.scale)};
	}
	lengthTo(t: number)			{ return this.shape.lengthTo(this.getT(t)); }
}
*/
type shapeSlice<S> = S & {
	getT(t: number): number;
	slice(t0: number, t1:number): shapeSlice<S>;
}

export function shapeSlice<T extends groupOps<T>, S extends curve<T> & Partial<measured>>(base: S, t0: number, t1: number): shapeSlice<S> {
	const scale	= t1 - t0;
	const shape	= Object.create(base);

	const getT = (t: number) => t * scale + t0;

	shape.getT			= getT;
	shape.evaluate		= (t: number) => base.evaluate(getT(t));
	shape.tangent		= (t: number) => base.tangent(getT(t)).scale(scale);
	shape.evaluateWithDir = (t: number) => {
		const result = base.evaluateWithDir(getT(t));
		return {
			pos: result.pos,
			dir: result.dir.scale(scale)
		};
	};
	const {lengthTo} = base;
	if (lengthTo)
		shape.lengthTo	= (t: number) => lengthTo.call(base, getT(t));
	shape.slice		= (t0: number, t1: number) => { return shapeSlice(base, getT(t0), getT(t1)); };

	return shape;
}

export function distanceToPoint<T extends vops<T>>(b: shape<T>, p: T, steps = 10): number {
	let minDist = 1e9;
	let last	= b.evaluate(0);
	for (let i = 1; i <= steps; i++) {
		const pos	= b.evaluate(i / steps);
		const dist	= new line<T>(last, pos).distanceToPoint(p);
		minDist		= dist < minDist ? dist : minDist;
		last		= pos;
	}

	return minDist;
}

export function distanceToT<T extends vops<T>>(b: shape<T>, distance: number, steps = 10, tol = 1e-6): number {
	//const length = b.lengthTo;
	//const S = length(1);
	const S = b.lengthTo(1);
	if (distance < 0)
		distance += S;
	distance = Math.max(0, Math.min(distance, S));

	return NewtonRaphson(
		t => b.lengthTo(t) - distance,
		t => b.tangent(t).len(),
		distance / S,	// Initial guess: Linear interpolation
		steps,
		tol
	);
}

//-----------------------------------------------------------------------------
//	line
//-----------------------------------------------------------------------------

// The even-odd crossing a segment (a, b) contributes to a horizontal ray cast from p towards +x: the per-edge test
// both the polygon and the glyph-outline distance fields run, shared here so the two cannot drift apart. Half-open
// in y, so a vertex shared by two edges is counted by the edge arriving at it and not by the one leaving it, and
// taken only when p is left of the crossing, since the ray goes towards +x.
export function crossesRay(p: float2, a: float2, b: float2): boolean {
	const	e = b.sub(a), w = p.sub(a);
	const	c0 = p.y >= a.y;
	return c0 === (p.y < b.y) && c0 === (e.x * w.y > e.y * w.x);
}

export class line<T extends vops<T>> implements curve<T>, measured {
	constructor(public p0: T, public p1: T) {}

	dir() 				{ return this.p1.sub(this.p0); }
	len() 				{ return this.dir().len(); }
	evaluate(t: number) { return this.p0.scale(1 - t).add(this.p1.scale(t)); }
	tangent()			{ return this.dir(); }
	evaluateWithDir(t: number) {
		return {pos: this.evaluate(t), dir: this.p1.sub(this.p0)};
	}
	lengthTo(t: number)	{ return t * this.len(); }
	closestParam(p: T) {
		const   d = this.dir();
		// a segment with no length has no direction to project onto, and `|| 1` keeps that 0/0 from making every distance NaN
		return Math.max(Math.min(p.sub(this.p0).dot(d) / (d.lensq() || 1), 1), 0);
	}
	closestPoint(p: T) {
		return this.p0.add(this.dir().scale(this.closestParam(p)));
	}
	side(p: T) {
		return this.dir().cross(p.sub(this.p0));
	}
	distanceSq(p: T): number {
		const	c = this.closestPoint(p).sub(p);
		return c.lensq();
	}
	distanceToPoint(p: T): number {
		return Math.sqrt(this.distanceSq(p));
	}
	matrix() {
		return {x: this.dir(), y: this.dir().perp(), z: this.p0};
	}
}

export class line2 extends line<float2> {
	intersection(b: line2, colinear = 1e-9) {
		const	d = this.dir().cross(b.dir());
		return Math.abs(d) < colinear ? mid(this.p0, b.p0) : this.evaluate(b.p0.sub(this.p0).cross(b.dir()) / d);
	}
	crossings(p: float2): boolean {
		return crossesRay(p, this.p0, this.p1);
	}
	/** The signed crossing of a ray from p towards +x: 1 going up, -1 going down */
	winding(p: float2) {
		return this.crossings(p) ? (this.p1.y > this.p0.y ? 1 : -1) : 0;
	}
	support(dir: float2): number {
		const d = this.dir();
		const t = dir.cross( d);
		return t > 0 ? this.p0.cross(d) / t : Infinity;
	}

}


//-----------------------------------------------------------------------------
//	circle
//-----------------------------------------------------------------------------

export class circle implements shape<float2> {
	constructor(public centre: float2, public radius: number) {}
	evaluate(t: number) {
		return this.centre.add(float2.cossin(t * Math.PI * 2).scale(this.radius));
	}
	tangent(t: number) {
		return float2.cossin((t + .25) * Math.PI * 2).scale(this.radius * Math.PI * 2);
	}
	evaluateWithDir(t: number) {
		const cs = float2.cossin(t * Math.PI * 2).scale(this.radius);
		return {pos: this.centre.add(cs), dir: cs.perp().scale(Math.PI * 2)};
	}
	lengthTo(t: number) {
		return t * Math.PI * 2 * this.radius;
	}
}

export class ellipse implements shape<float2> {
	constructor(public centre: float2, public radii: float2) {}
	evaluate(t: number) {
		return this.centre.add(float2.cossin(t * Math.PI * 2).mul(this.radii));
	}
	tangent(t: number) {
		return float2.cossin((t + .25) * Math.PI * 2).mul(this.radii).scale(Math.PI * 2);
	}
	evaluateWithDir(t: number) {
		const cs = float2.cossin(t * Math.PI * 2).mul(this.radii);
		return {pos: this.centre.add(cs), dir: cs.perp().scale(Math.PI * 2)};
	}
	lengthTo(t: number) {
		return GaussLegendre(t, u => this.tangent(u).len(), weights5);
	}
	contains(p: float2): boolean {
		const d = p.sub(this.centre).div(this.radii);
		return d.lensq() <= 1;
	}
}

// The points u of the unit circle whose images under e include every local minimum of the distance to p round the whole
// ellipse (and, inside the evolute, its other stationary points too). p is in the space where the ellipse is the unit circle
export function ellipseStationary(radii: float2, p: float2): float2[] {
	let		a = radii.x, b = radii.y;

	if (Math.abs(a - b) < 1e-6 * Math.max(a, b)) {
		// a circle: the nearest point is in the direction of p
		return [normalise(p)];
	}

	// (https://iquilezles.org/articles/ellipsedist/);
	// by symmetry work in the first quadrant, with x the smaller coordinate
	const	signs	= float2(p.x < 0 ? -1 : 1,	p.y < 0 ? -1 : 1);
	let		x		= Math.abs(p.x), y = Math.abs(p.y);
	const	swap	= x > y;
	if (swap)
		[x, y, a, b]	= [y, x, b, a];

	const	pts: float2[] = [];
	const	add = (cc: number, si: number) => pts.push((swap ? float2(si, cc) : float2(cc, si)).mul(signs));

	const	k	= b * b - a * a;
	const	m	= a * a * x / k, m2 = m * m;
	const	n	= b * b * y / k, n2 = n * n;
	const	c	= (m2 + n2 - 1) / 3, c2 = c * c, c3 = c2 * c;
	const	d	= c3 + m2 * n2;
	const	q	= d + m2 * n2;
	const	g	= m + m * n2;

	if (d < 0) {
		// inside the evolute: four real roots, which are the signed sums of the same three square roots, the signs
		// flipped in pairs. The sine follows from the stationarity condition s = n c / (c + m)
		const 	h	= Math.acos(q / c3) / 3;
		const 	s	= Math.cos(h) + 2;
		const 	t	= Math.sin(h) * Math.sqrt(3);
		const 	rx	= Math.sqrt(m2 - c * (s + t)) * (k < 0 ? -1 : 1);
		const 	ry	= Math.sqrt(m2 - c * (s - t));
		const	w	= Math.abs(g) / (rx * ry) * (k < 0 ? -1 : 1);
		for (const R of [ry + rx + w, ry - rx - w, -ry + rx - w, -ry - rx + w]) {
			const	cc = (R - m) / 2;
			if (cc >= -1 - 1e-9 && cc <= 1 + 1e-9) {
				const	cl = Math.min(Math.max(cc, -1), 1), si = Math.sqrt(1 - cl * cl), sg = n * cl * (cl + m);
				if (sg >= 0)
					add(cl, si);
				if (sg <= 0)
					add(cl, -si);
			}
		}
	} else {
		const	h	= 2 * m * n * Math.sqrt(d);
		const	s	= Math.cbrt(q + h);
		const	t	= c2 / s;
		const	rx	= -(s + t) - 4 * c + 2 * m2;
		const	ry	= (s - t) * Math.sqrt(3);
		const	rm	= Math.hypot(rx, ry);
		const 	co	= ((ry / Math.sqrt(rm - rx) + 2 * g / rm) - m) / 2;
		if (isFinite(co)) {
			const	cc	= Math.min(Math.max(co, 0), 1);
			add(cc, Math.sqrt(1 - cc * cc));
		}
	}
	return pts;
}

//-----------------------------------------------------------------------------
//	beziers
//-----------------------------------------------------------------------------

// spline()'s polynomial form needs ring coefficients, so a curve of curves gets never. A conditional return type rather than a
// `this` parameter, which would stop spline() being called on a bezier2 | bezier3 (the two `this` types get intersected)
type polynomialOf<T> = T extends coeffOps<T> ? Polynomial<T> : never;

// Beziers only need their control points to form a vector space, and form one themselves, so they nest: bezier3<bezier2<float3>>
export class bezier2<T extends groupOps<T>> implements curve<T>, groupOps<bezier2<T>> {
	constructor(public c0: T, public c1: T, public c2: T) {}
	dup()				{ return new bezier2(this.c0.dup(), this.c1.dup(), this.c2.dup()); }
	neg()				{ return new bezier2(this.c0.neg(), this.c1.neg(), this.c2.neg()); }
	scale(b: number)	{ return new bezier2(this.c0.scale(b), this.c1.scale(b), this.c2.scale(b)); }
	add(b: bezier2<T>)	{ return new bezier2(this.c0.add(b.c0), this.c1.add(b.c1), this.c2.add(b.c2)); }
	sub(b: bezier2<T>)	{ return new bezier2(this.c0.sub(b.c0), this.c1.sub(b.c1), this.c2.sub(b.c2)); }
	get control()		{ return [this.c0, this.c1, this.c2]; }

	map<U extends groupOps<U>>(f: (c: T) => U) { return new bezier2(f(this.c0), f(this.c1), f(this.c2)); }
	
	evaluate(t: number) {
		return this.c0.scale((1 - t) * (1 - t)).add(this.c1.scale(2 * t * (1 - t))).add(this.c2.scale(t * t));
	}
	tangent(t: number) {
		return this.c0.scale(2 * t - 2).add(this.c1.scale(2 - t * 4)).add(this.c2.scale(t * 2));
	}
	evaluateWithDir(t: number) {
		return {
			pos: this.evaluate(t),
			dir: this.tangent(t)
		};
	}
	lengthTo(this: {tangent(t: number): {len(): number}}, t: number) {
		return GaussLegendre(t, u => this.tangent(u).len(), weights5);
	}
	split() {
		const	p0	= mid(this.c0,	this.c1	),
				p1	= mid(this.c1,	this.c2	),
				cs	= mid(p0,		p1		);
		return new bezierSpline2<T>([this.c0, p0, cs, p1, this.c2]);
	}
	splitAt(t = 0.5) {
		const	p0	= lerp(this.c0,	this.c1,	t),
				p1	= lerp(this.c1,	this.c2,	t),
				cs	= lerp(p0,		p1,			t);
		return new bezierSpline2<T>([this.c0, p0, cs, p1, this.c2]);
	}
	slice(t0: number, t1: number) {
		const b = t0 ? this.splitAt(t0).get(1) : this;
		return t1 === 1 ? b : b.splitAt((t1 - t0) / (1 - t0)).get(0);
	}
	spline(): polynomialOf<T>	{
		return Polynomial<any>([
			this.c0,	//t
			this.c1.sub(this.c0).scale(2),	//t
			this.c0.add(this.c2).sub(this.c1.scale(2)),	//t^2
		]) as polynomialOf<T>;
	}
}

export class bezier3<T extends groupOps<T>> implements curve<T>, groupOps<bezier3<T>> {
	constructor(public c0: T, public c1: T, public c2: T, public c3: T) {}
	dup()				{ return new bezier3(this.c0.dup(), this.c1.dup(), this.c2.dup(), this.c3.dup()); }
	neg()				{ return new bezier3(this.c0.neg(), this.c1.neg(), this.c2.neg(), this.c3.neg()); }
	scale(b: number)	{ return new bezier3(this.c0.scale(b), this.c1.scale(b), this.c2.scale(b), this.c3.scale(b)); }
	add(b: bezier3<T>)	{ return new bezier3(this.c0.add(b.c0), this.c1.add(b.c1), this.c2.add(b.c2), this.c3.add(b.c3)); }
	sub(b: bezier3<T>)	{ return new bezier3(this.c0.sub(b.c0), this.c1.sub(b.c1), this.c2.sub(b.c2), this.c3.sub(b.c3)); }
	get control()		{ return [this.c0, this.c1, this.c2, this.c3]; }

	map<U extends groupOps<U>>(f: (c: T) => U) { return new bezier3(f(this.c0), f(this.c1), f(this.c2), f(this.c3)); }

	evaluate(t: number) {
		const u  = 1 - t;
		const u2 = u * u;
		const t2 = t * t;
		return this.c0.scale(u2 * u).add(this.c1.scale(3 * t * u2)).add(this.c2.scale(3 * t2 * u)).add(this.c3.scale(t2 * t));
	}
	tangent(t: number) {
		const u  = 1 - t;
		const u2 = u * u;
		const t2 = t * t;
		return this.c0.scale(-3 * u2).add(this.c1.scale(3 * (1 - 4 * t + 3 * t2))).add(this.c2.scale(3 * t * (2 - 3 * t))).add(this.c3.scale(3 * t2));
	}
	evaluateWithDir(t: number) {
		return {
			pos: this.evaluate(t),
			dir: this.tangent(t)
		};
	}

	lengthTo(this: {tangent(t: number): {len(): number}}, t: number): number {
		return GaussLegendre(t, u => this.tangent(u).len(), weights5);
	}
	split() {
		const	h	= mid(this.c1,	this.c2	),
				cl1 = mid(this.c0,	this.c1	),
				cr2 = mid(this.c2,	this.c3	),
				cl2 = mid(cl1,		h		),
				cr1 = mid(h,		cr2		),
				cs	= mid(cl2,		cr1		);
		return new bezierSpline3([this.c0, cl1, cl2, cs, cr1, cr2, this.c3]);
	}
	splitAt(t = 0.5) {
		const	h	= lerp(this.c1,	this.c2,	t),
				cl1 = lerp(this.c0,	this.c1,	t),
				cr2 = lerp(this.c2,	this.c3,	t),
				cl2 = lerp(cl1,		h,			t),
				cr1 = lerp(h,		cr2,		t),
				cs	= lerp(cl2,		cr1,		t);
		return new bezierSpline3([this.c0, cl1, cl2, cs, cr1, cr2, this.c3]);
	}
	slice(t0: number, t1: number) {
		const b = t0 ? this.splitAt(t0).get(1) : this;
		return t1 === 1 ? b : b.splitAt((t1 - t0) / (1 - t0)).get(0);
	}

	spline(): polynomialOf<T>	{
		return Polynomial<any>([
			this.c0,	//t
			this.c1.sub(this.c0).scale(3),	//t
			this.c0.add(this.c2).scale(3).sub(this.c1.scale(6)),	//t^2
			this.c3.sub(this.c0).add(this.c1.sub(this.c2).scale(3))	//t^3
		]) as polynomialOf<T>;
	}
}

//-----------------------------------------------------------------------------
//	bezier patch
//-----------------------------------------------------------------------------
export type bezier<T extends groupOps<T>> = bezier2<T> | bezier3<T>;

const mapBezier		= <T extends groupOps<T>, U extends groupOps<U>>(b: bezier<T>, f: (c: T) => U): bezier<U> => b instanceof bezier2 ? b.map(f) : b.map(f);
const sliceBezier	= <T extends groupOps<T>>(b: bezier<T>, t0: number, t1: number): bezier<T> => b instanceof bezier2 ? b.slice(t0, t1) : b.slice(t0, t1);

/** A tensor-product patch over the unit square: a bezier in v whose control points are beziers in u */
export class bezierPatch<T extends vops<T>> {
	constructor(public rows: bezier<bezier<T>>) {}
	evaluate(uv: float2)	{ return this.rows.evaluate(uv.y).evaluate(uv.x); }
	du(uv: float2)			{ return this.rows.evaluate(uv.y).tangent(uv.x); }
	dv(uv: float2)			{ return this.rows.tangent(uv.y).evaluate(uv.x); }
	get control(): T[]		{ return this.rows.control.flatMap(row => row.control); }
	// the curve across it at v, and down it at u
	isoU(v: number)			{ return this.rows.evaluate(v); }
	isoV(u: number)			{ return mapBezier(this.rows, row => row.evaluate(u)); }
	map<U extends vops<U>>(f: (c: T) => U) { return new bezierPatch(mapBezier(this.rows, row => mapBezier(row, f))); }
	/** The part of it over r, as a patch over the unit square; it lies in the hull of its control points */
	slice(r: float2.extent) { return new bezierPatch(mapBezier(sliceBezier(this.rows, r.min.y, r.max.y), row => sliceBezier(row, r.min.x, r.max.x))); }
	/** The parameters nearest p: from the nearest of a 9 x 9 grid, by Gauss-Newton on the distance; they may be off the square */
	closestParam(p: T): float2 {
		const	grid	= Array.from({length: 81}, (_, k) => float2((k % 9) / 8, Math.floor(k / 9) / 8));
		let		uv		= grid.reduce((best, g) => this.evaluate(g).sub(p).lensq() < this.evaluate(best).sub(p).lensq() ? g : best);
		for (let i = 0; i < 32; i++) {
			const	r	= p.sub(this.evaluate(uv)), su = this.du(uv), sv = this.dv(uv);
			const	a	= su.lensq(), b = su.dot(sv), c = sv.lensq(), det = a * c - b * b;
			if (!det)
				break;
			const	step	= float2((c * su.dot(r) - b * sv.dot(r)) / det, (a * sv.dot(r) - b * su.dot(r)) / det);
			uv	= uv.add(step);
			if (step.lensq() < 1e-30)
				break;
		}
		return uv;
	}
}

/** Where on a 2D patch p is, or undefined if it is not on it */
export function bezierPatchFind(patch: bezier<bezier<float2>>, p: float2): float2 | undefined {
	const	b	= new bezierPatch(patch), t = b.closestParam(p), e = 1e-6;
	return t.x >= -e && t.y >= -e && t.x <= 1 + e && t.y <= 1 + e && b.evaluate(t).sub(p).len() < 1e-3 * (1 + p.len()) ? t : undefined;
}

//-----------------------------------------------------------------------------
//	splines (sequence of connected lines or beziers)
//-----------------------------------------------------------------------------

abstract class spline<T extends groupOps<T>, S extends curve<T>> implements curve<T> {
	constructor(public control: T[]) {}

	abstract get length(): number;
	abstract get(index: number): S;

	[Symbol.iterator](): IterableIterator<S> {
		let index = 0;
		return {
			next: () => {
				return index < this.length
					? { value: this.get(index++) as S, done: false }
					: { value: undefined, done: true };
			},
			[Symbol.iterator]() {
				return this;
			}
		};
	}

	evaluate(t: number) {
		const t1 = t * this.length;
		return this.get(Math.floor(t1)).evaluate(t1 % 1);
	}
	tangent(t: number) {
		const t1 = t * this.length;
		return this.get(Math.floor(t1)).tangent(t1 % 1);
	}
	evaluateWithDir(t: number) {
		const t1 = t * this.length;
		return this.get(Math.floor(t1)).evaluateWithDir(t1 % 1);
	}
	lengthTo(this: spline<T, S & {lengthTo(t: number): number}>, t: number) {
		const t1 = t * this.length;
		let i = 0, sum = 0;
		while (i + 1 < t1)
			sum += this.get(i++).lengthTo(1);
		return sum + this.get(i).lengthTo(t1 - i);
	}
}

export class polygon<T extends vops<T>> extends spline<T, line<T>> {
	public get length() {
		return this.control.length;
	}
	public get(i: number): line<T> {
		return new line<T>(this.control[i], this.control[(i + 1) % this.control.length]);
	}
	slice(t0: number, t1: number) {
		const p0 = this.evaluate(t0), p1 = this.evaluate(t1);
		const i0 = Math.floor(t0 * this.length);
		const i1 = Math.floor(t1 * this.length);
		return new bezierSpline2([p0, ...this.control.slice(i0 + 1, i1 + 1), p1]);
	}

	// the two coordinate axes to flatten onto: for 3D, drop the axis the Newell normal points along most
	private axes(): [number, number] {
		const v = this.control.map(c => c._values);
		if (v[0].length === 2)
			return [0, 1];
		const n = [0, 0, 0];
		v.forEach((a, k) => {
			const b = v[(k + 1) % v.length];
			n[0] += (a[1] - b[1]) * (a[2] + b[2]);
			n[1] += (a[2] - b[2]) * (a[0] + b[0]);
			n[2] += (a[0] - b[0]) * (a[1] + b[1]);
		});
		const m = n.map(Math.abs), d = m.indexOf(Math.max(...m));
		return d === 0 ? [1, 2] : d === 1 ? [0, 2] : [0, 1];
	}

	private flatten(p: T) {
		const [i, j] = this.axes();
		return {
			pts: this.control.map(c => float2(c._values[i], c._values[j])),
			q: float2(p._values[i], p._values[j])
		};
	}

	// even-odd: works for concave polygons; for 3D, p is tested against the polygon projected along its dominant normal axis
	inside(p: T) {
		const {pts, q} = this.flatten(p);
		return pts.reduce((odd, a, k) => odd !== crossesRay(q, a, pts[(k + 1) % pts.length]), false);
	}

	// only valid for convex polygons: p must lie on the same side of every edge
	convexInside(p: T) {
		const {pts, q} = this.flatten(p);
		let sign = 0;
		for (let k = 0; k < pts.length; k++) {
			const a = pts[k], c = pts[(k + 1) % pts.length].sub(a).cross(q.sub(a));
			if (c !== 0) {
				if (sign && (c > 0) !== (sign > 0))
					return false;
				sign = c;
			}
		}
		return true;
	}

}

export class bezierSpline2<T extends groupOps<T>> extends spline<T, bezier2<T>> {
	get length() {
		return (this.control.length - 1) / 2;
	}
	get(i: number): bezier2<T> {
		return new bezier2(this.control[i * 2], this.control[i * 2 + 1], this.control[i * 2 + 2]);
	}
	slice(t0: number, t1: number) {
		const t0a = t0 * this.length, i0 = Math.floor(t0a);
		const t1a = t1 * this.length, i1 = Math.floor(t1a);
		if (i0 === i1) {
			const b0 = this.get(i0).slice(t0a - i0, t1a - i0);
			return new bezierSpline2([b0.c0, b0.c1, b0.c2]);
		}
		const b0 = this.get(i0).slice(t0a - i0, 1);
		const b1 = this.get(i1).slice(0, t1a - i1);
		return new bezierSpline2([b0.c0, b0.c1, ...this.control.slice((i0 + 1) * 2, i1 * 2), b1.c0, b1.c1, b1.c2]);
	}
}

export class bezierSpline3<T extends groupOps<T>> extends spline<T, bezier3<T>> {
	get length() {
		return (this.control.length - 1) / 3;
	}
	get(i: number): bezier3<T> {
		return new bezier3(this.control[i * 3], this.control[i * 3 + 1], this.control[i * 3 + 2], this.control[i * 3 + 3]);
	}
	slice(t0: number, t1: number) {
		const t0a = t0 * this.length, i0 = Math.floor(t0a);
		const t1a = t1 * this.length, i1 = Math.floor(t1a);
		if (i0 === i1) {
			const b0 = this.get(i0).slice(t0a - i0, t1a - i0);
			return new bezierSpline3([b0.c0, b0.c1, b0.c2, b0.c3]);
		}
		const b0 = this.get(i0).slice(t0a - i0, 1);
		const b1 = this.get(i1).slice(0, t1a - i1);
		return new bezierSpline3([b0.c0, b0.c1, b0.c2, ...this.control.slice((i0 + 1) * 3, i1 * 3), b1.c0, b1.c1, b1.c2, b1.c3]);
	}
}

//-----------------------------------------------------------------------------
//	reduce spline<bezier3> to spline<bezier2>
//-----------------------------------------------------------------------------

function curvature_from_tangent(t: Polynomial<float2>) {
	const	t2	= t.deriv();
	return t.map(c => c.x).mul(t2.map(c => c.y)).sub(t2.map(c => c.x).mul(t.map(c => c.y)));
}

export function reduce_spline(b: bezier3<float2>, max: number, tol: number) : bezierSpline2<float2> {
	const	p		= [b.c0];
	const	tol2	= tol * tol;
	const	half	= (max: number) => (p.length + max) / 2;

	function simple(b3: bezier3<float2>, max: number) {
		let c1: float2;
	
		if (approx_equal(b3.c3, b3.c1)) {
			c1 = b3.c2;
		} else if (approx_equal(b3.c2, b3.c3)) {
			c1 = b3.c1;
		} else {
			const	t0	= new line2(b3.c0, b3.c1);
			const	t1	= new line2(b3.c3, b3.c2);
			//c1	= colinear(t0.dir(), t1.dir()) ? mid(b3.c0, b3.c3) : t0.evaluate(intersectionT2(t0, t1));
			c1	= t0.intersection(t1);
		}
		
		if (p.length + 2 * 2 < max) {
			const 	b2 		= new bezier2<float2>(b3.c0, c1, b3.c3);
			const	p2		= b2.evaluate(0.5);
			const	s0		= b3.spline().sub(p2);
			const	sx		= s0.map(c => c.x), sy = s0.map(c => c.y);
			const	s		= sx.mul(sx).add(sy.mul(sy)).deriv();
			const	root	= refine_roots(s, [0.5], 2);
			const	p3		= b3.evaluate(root[0]);
	
			if (p3.sub(p2).lensq() > tol2) {
				const	c	= b3.split();
				simple(c.get(0), half(max));
				simple(c.get(1), max);
				return;
			}
		}
		p.push(c1);
		p.push(b3.c3);
	}
	
	function checked(b3: bezier3<float2>, max: number) {
		if (p.length + 2 * 2 < max) {
			const	t0	= b3.tangent(0);
			const	s	= b3.spline().deriv();
			const	s2	= s.map(c => c.dot(t0));
			const	root = Math.min(...s2.realRoots().filter(t => t > 0 && t < 0.9));
			if (root < 1) {
				const	c	= b3.splitAt(root);
				simple(c.get(0), half(max));
				checked(c.get(1), max);
				return;
			}
		}
		simple(b3, max);
	}

	// split at inflection points
	const	inflections	= curvature_from_tangent(b.spline().deriv()).realRoots().filter(t => t > 0.05 && t < 0.95).sort((x, y) => x - y);
	let		rest		= b;
	inflections.forEach((t, i) => {
		const	t0	= inflections[i - 1] ?? 0;
		const	c	= rest.splitAt((t - t0) / (1 - t0));
		checked(c.get(0), p.length + (max - p.length) / (inflections.length + 1 - i));
		rest	= c.get(1);
	});
	checked(rest, max);
	return new bezierSpline2(p);
}

// The parameter of the point of a quadratic or cubic Bezier nearest p, and its squared distance
export function bezierClosest(p: float2, bez: bezier2<float2> | bezier3<float2>) {
	const s	= bez.spline().sub(p);
	const d = s.mul(s).map(c => c.x + c.y);
	const t = [0, 1, ...d.deriv().realRoots().filter(t => t > 0 && t < 1)].reduce((a, b) => d.evaluate(b) < d.evaluate(a) ? b : a);
	return {t, distSq: d.evaluate(t)};
}

// Unsigned squared distance from p to the quadratic or cubic Bezier through a, control point c, and b
export function bezierDistanceSq(p: float2, bez: bezier2<float2> | bezier3<float2>): number {
	return bezierClosest(p, bez).distSq;
}

// The number of crossings quadratic or cubic Bezier contributes to a horizontal ray cast from p towards +x
export function bezierCrossings(p: float2, bez: bezier2<float2> | bezier3<float2>): number {
	const s = bez.spline().sub(p);
	const x = s.map(c => c.x);
	const y = s.map(c => c.y);
	const dy = y.deriv();
	let n = 0;
	for (const t of y.realRoots()) {
		if (t >= 0 && t < 1 && Math.abs(dy.evaluate(t)) > 1e-12 && x.evaluate(t) > 0)
			++n;
	}
	return n;
}

// Is control point p, relative to chord start, within tol of the chord segment d (d2 = |d|^2)?
function nearChord(d: float2, d2: number, p: float2, tol2: number) {
	if (d2 < tol2)
		return p.lensq() < tol2;
	const t = d.dot(p);
	return t >= 0 && t <= d2 && d.cross(p) ** 2 < tol2 * d2;
}

export function bezier2Flatten(out: float2[], b: bezier2<float2>, tol: number, maxDepth = 24) {
	const tol2 = tol * tol;
	const recurse = (b: bezier2<float2>, depth: number) => {
		while (depth < maxDepth) {
			const d = b.c2.sub(b.c0);
			if (nearChord(d, d.lensq(), b.c1.sub(b.c0), tol2))
				return;
			const c = b.split();
			recurse(c.get(0), depth + 1);
			b = c.get(1);
			out.push(b.c0);
			++depth;
		}
	}
	recurse(b, 0);
	out.push(b.c2);
}

export function bezier3Flatten(out: float2[], b: bezier3<float2>, tol: number, maxDepth = 24) {
	const tol2 = tol * tol;
	const recurse = (b: bezier3<float2>, depth: number) => {
		while (depth < maxDepth) {
			const d = b.c3.sub(b.c0), d2 = d.lensq();
			if (nearChord(d, d2, b.c1.sub(b.c0), tol2) && nearChord(d, d2, b.c2.sub(b.c0), tol2))
				return;
			const c = b.split();
			recurse(c.get(0), depth + 1);
			b = c.get(1);
			out.push(b.c0);
			++depth;
		}
	}
	recurse(b, 0);
	out.push(b.c3);
}
