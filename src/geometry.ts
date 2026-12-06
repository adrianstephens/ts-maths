import type {groupOps} from './core.js'
import {vops, float2, float2x3, normalise, approx_equal, mid, lerp} from './vector.js';
import { type coeffOps, Polynomial, refine_roots, legendreTable} from './polynomial.js';

const inUnit		= (uv: float2) => uv.x >= 0 && uv.x <= 1 && uv.y >= 0 && uv.y <= 1;
const TAU			= 2 * Math.PI;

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

const weights5 = legendreTable(5);

function gaussLegendre(F: (t: number) => number, a: number, b: number) {
	const h = (b - a) / 2;
	return weights5.reduce((sum, [x, w]) => sum + w * F(a + h * (x + 1)), 0) * h;
}

// ∫ F over [a, b], a piece halved until its halves agree with it within its share of 1e-10 of the whole. The share halving
// too is what lets a piece holding a kink in F (|c'| at a cusp) stop, where a per-piece relative test never would
function integrate(F: (t: number) => number, a: number, b: number) {
	const	whole	= gaussLegendre(F, a, b);
	const	refine	= (a: number, b: number, whole: number, tol: number): number => {
		const	m = (a + b) / 2, l = gaussLegendre(F, a, m), r = gaussLegendre(F, m, b);
		return Math.abs(l + r - whole) <= tol ? l + r : refine(a, m, l, tol / 2) + refine(m, b, r, tol / 2);
	};
	return refine(a, b, whole, 1e-10 * Math.abs(whole));
}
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

export class plane3 extends plane<float3> {
	static fromVerts(p0: float3, p1: float3) {
		return plane.fromVert(p1.sub(p0).perp(), p0);
	}
}

export function colinear<C extends vops<C>>(p1: C, p2: C, epsilon = 1e-9) {
	return p1.dot(p2) > (p1.len() * p2.len()) * (1 - epsilon);
}

//-----------------------------------------------------------------------------
//	shape
//-----------------------------------------------------------------------------

// lengthTo, closestParam and bounds only make sense for some values (with a length, a min and max): the `this` type gates the call
type normedCurve = {tangent(t: number): {len(): number}};
type vector<T> = T & vops<any>;

export interface curve<T extends groupOps<T>> {
	evaluate(t: number): T;
	tangent(t: number): T;
	evaluateWithDir(t: number) : {pos: T, dir: T};
	slice(t0: number, t1: number): curve<T>;		// the piece from t0 to t1, as a shape of the same kind
}
export abstract class shape<T extends groupOps<T>> implements curve<T> {
	abstract evaluate(t: number): T;
	abstract tangent(t: number): T;
	abstract evaluateWithDir(t: number): {pos: T, dir: T};
	abstract closestParam(this: normedCurve, q: T): number;
	abstract bounds(this: curve<vector<T>>): extentOf<T>;
	abstract slice(t0: number, t1: number): shape<T>;		// the piece from t0 to t1, as a shape of the same kind

	transform(this: shape<float2>, m: float2x3): shape<float2>		{ return new affine2d(this, m); }
	lengthTo(this: normedCurve, t: number): number					{ return integrate(u => this.tangent(u).len(), 0, t); }
	closestPoint(this: shape<T> & normedCurve, q: T): T				{ return this.evaluate(this.closestParam(q)); }
	distanceSq(this: shape<vector<T>>, p: vector<T>): number 		{ return distanceSqTo(this, p); }
	distanceToPoint(this: shape<vector<T>>, p: vector<T>): number	{ return Math.sqrt(this.distanceSq(p)); }
}

export class affine2d extends shape<float2> {
	constructor(readonly shape: shape<float2>, readonly frame: float2x3) { super(); }
	evaluate(t: number)				{ return this.frame.mulPos(this.shape.evaluate(t)); }
	tangent(t: number)				{ return this.frame.mulDir(this.shape.tangent(t)); }
	evaluateWithDir(t: number)		{ const {pos, dir} = this.shape.evaluateWithDir(t); return {pos: this.frame.mulPos(pos), dir: this.frame.mulDir(dir)}; }
	bounds()						{ return this.frame.transformExtent(this.shape.bounds()); }
	slice(t0: number, t1: number)	{ return new affine2d(this.shape.slice(t0, t1), this.frame); }
	transform(m: float2x3)			{ return new affine2d(this.shape, m.mulAffine(this.frame)); }
	// the inner shape's nearest point (a shape over [0, 1]) carried out is the nearest only under a similarity: it and the
	// nearest of 33 samples are refined by Newton on (pos - p) . dir, whose dir' is taken by differences
	closestParam(p: float2) {
		const	clamp	= (t: number) => Math.min(1, Math.max(0, t));
		const	dist	= (t: number) => this.evaluate(t).sub(p).lensq();
		const	nearer	= (a: number, b: number) => dist(b) < dist(a) ? b : a;
		const	refine	= (t: number) => {
			for (let i = 0; i < 32; i++) {
				const	{pos, dir} = this.evaluateWithDir(t), off = pos.sub(p);
				const	slope	= dir.lensq() + off.dot(this.tangent(t + 1e-6).sub(this.tangent(t - 1e-6)).scale(0.5e6));
				const	next	= clamp(t - off.dot(dir) / (slope > 0 ? slope : dir.lensq()));
				if (Math.abs(next - t) <= 1e-15)
					break;
				t = next;
			}
			return t;
		};
		const	starts	= [clamp(this.shape.closestParam(this.frame.inverse().mulPos(p))), Array.from({length: 33}, (_, i) => i / 32).reduce(nearer)];
		return [...starts, ...starts.map(refine)].reduce(nearer);
	}
}

// the vector maths of shape's distanceSq, where a vector type is in scope: a generic distanceSq would stop overrides specialising
function distanceSqTo<V extends vops<V>>(s: {closestPoint(p: V): V}, p: V) {
	return s.closestPoint(p).sub(p).lensq();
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
	// (b - a) x (p - a) written out: this runs for every edge of every point asked about, so it makes nothing
	const	c0 = p.y >= a.y;
	return c0 === (p.y < b.y) && c0 === ((b.x - a.x) * (p.y - a.y) > (b.y - a.y) * (p.x - a.x));
}

/** How many times a closed polygon goes round p, anticlockwise positive (inside by the non-zero rule where it is not zero; contours add) */
export function polygonWinding(p: float2, pts: float2[]): number {
	let		w = 0;
	for (let i = 0, j = pts.length - 1; i < pts.length; j = i++) {
		if (crossesRay(p, pts[j], pts[i]))
			w += pts[i].y > pts[j].y ? 1 : -1;
	}
	return w;
}

export class line<T extends vops<T>> extends shape<T> {
	constructor(public p0: T, public p1: T) { super(); }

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
	bounds() {
		return extent([this.p0, this.p1]);
	}
	slice(t0: number, t1: number): line<T> {
		return new line(this.evaluate(t0), this.evaluate(t1));
	}
	side(p: T) {
		return this.dir().cross(p.sub(this.p0));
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

export class circle extends shape<float2> {
	constructor(public centre: float2, public radius: number) { super(); }
	/** The circle a fraction t of the way from a to b: its centre and radius both */
	static lerp(a: circle, b: circle, t: number) {
		return new circle(lerp(a.centre, b.centre, t), a.radius + (b.radius - a.radius) * t);
	}
	/** The circle through three points, or undefined if they are in a line */
	static through(a: float2, b: float2, c: float2) {
		const	ab = b.sub(a), ac = c.sub(a), d = 2 * ab.cross(ac);
		if (!d)
			return undefined;
		const	u = ab.perp().scale(ac.lensq()).sub(ac.perp().scale(ab.lensq())).scale(1 / d);
		return new circle(a.add(u), u.len());
	}
	// inside the circle through a, b, c (anticlockwise)
	static inside(a: float2, b: float2, c: float2, p: float2) {
		const	dx = a.x - p.x, dy = a.y - p.y, ex = b.x - p.x, ey = b.y - p.y, fx = c.x - p.x, fy = c.y - p.y;
		const	ap = dx * dx + dy * dy, bp = ex * ex + ey * ey, cp = fx * fx + fy * fy;
		return dx * (ey * cp - bp * fy) - dy * (ex * cp - bp * fx) + ap * (ex * fy - ey * fx) > 0;
	}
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
	closestParam(q: float2): number {
		return Math.atan2(q.y - this.centre.y, q.x - this.centre.x) / (Math.PI * 2);
	}
	bounds() {
		return float2.extent.fromCentreHalf(this.centre, float2.broadcast(this.radius));
	}
	slice(t0: number, t1: number) {
		return ellipseArc.ofParams(float2x3(float2(this.radius, 0), float2(0, this.radius), this.centre), t0, t1);
	}
	transform(m: float2x3)	{ return this.slice(0, 1).transform(m); }

}

export class ellipse extends shape<float2> {
	constructor(public centre: float2, public radii: float2) { super(); }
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
	contains(p: float2): boolean {
		const d = p.sub(this.centre).div(this.radii);
		return d.lensq() <= 1;
	}
	// ellipseStationary wants positive radii, and is symmetric in each axis, so it is given q in the signed radii's unit-circle space
	closestParam(q: float2): number {
		const	d = q.sub(this.centre);
		return ellipseStationary(this.radii.abs(), d.div(this.radii))
			.reduce((a, b) => b.mul(this.radii).sub(d).lensq() < a.mul(this.radii).sub(d).lensq() ? b : a)
			.atan2() / (Math.PI * 2);
	}
	bounds()	{ return float2.extent.fromCentreHalf(this.centre, this.radii.abs()); }
	slice(t0: number, t1: number) {
		return ellipseArc.ofParams(float2x3(float2(this.radii.x, 0), float2(0, this.radii.y), this.centre), t0, t1);
	}
	transform(m: float2x3)	{ return this.slice(0, 1).transform(m); }
}

// The points u of the unit circle whose images under e include every local minimum of the distance to p round the whole
// ellipse (and, inside the evolute, its other stationary points too). p is in the space where the ellipse is the unit circle
export function ellipseStationary(radii: float2, p: float2): float2[] {
	let		a = radii.x, b = radii.y;

	if (Math.abs(a - b) < 1e-6 * Math.max(a, b)) {
		// a circle: the nearest point is in the direction of p, and at its centre every point is
		return [p.lensq() ? normalise(p) : float2(1, 0)];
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

/** A piece of an ellipse: frame maps the unit circle onto the ellipse, its x and y columns being the ellipse's perpendicular axes,
 *  and the arc goes from angle theta0 through sweep in the unit circle's space */
export class ellipseArc extends shape<float2> {
	// the piece from t0 to t1 of the whole ellipse that frame makes, parameterised as circle and ellipse are, once round in [0, 1]
	static ofParams(frame: float2x3, t0: number, t1: number) {
		return new ellipseArc(frame, t0 * Math.PI * 2, (t1 - t0) * Math.PI * 2);
	}
	constructor(public frame: float2x3, public theta0: number, public sweep: number) { super(); }
	// the parameter of the point of the arc at angle theta, where the angle is on the arc, or undefined
	param(theta: number): number | undefined {
		if (this.sweep === 0)
			return;
		const	tau	= Math.PI * 2;
		const	d	= (theta - this.theta0) % tau;
		const	a	= this.sweep > 0 ? (d < 0 ? d + tau : d) : (d > 0 ? d - tau : d);
		return this.sweep > 0 ? (a <= this.sweep ? a / this.sweep : undefined) : (a >= this.sweep ? a / this.sweep : undefined);
	}
	// p is in the space where the ellipse is the unit circle
	within(p: float2): boolean {
		return this.param(Math.atan2(p.y, p.x)) !== undefined;
	}
	evaluate(t: number)	{ return this.frame.mulPos(float2.cossin(this.theta0 + t * this.sweep)); }
	tangent(t: number)	{ return this.frame.mulDir(float2.cossin(this.theta0 + t * this.sweep).perp().scale(this.sweep));}
	evaluateWithDir(t: number) {
		const	cossin	= float2.cossin(this.theta0 + t * this.sweep);
		return {pos: this.frame.mulPos(cossin), dir: this.frame.mulDir(cossin.perp().scale(this.sweep))};
	}
	// x and y turn where their derivative vanishes: at the angle of the frame column that drives each, and opposite it
	monotoneBreaks() {
		return [Math.atan2(this.frame.y.x, this.frame.x.x), Math.atan2(this.frame.y.y, this.frame.x.y)]
			.flatMap(a => [a, a + Math.PI]).map(a => this.param(a)).filter(t => t !== undefined);
	}
	bounds(): float2.extent {
		return float2.extent.from([0, 1, ...this.monotoneBreaks()].map(t => this.evaluate(t)));
	}
	// the nearer end, or a point of the arc where the distance to p is stationary
	closestParam(p: float2) {
		const	radii	= float2(this.frame.x.len(), this.frame.y.len());
		const	inner	= ellipseStationary(radii, this.frame.inverse().mulPos(p)).map(u => this.param(u.atan2())).filter(t => t !== undefined);
		return [0, 1, ...inner].reduce((a, b) => this.evaluate(b).sub(p).lensq() < this.evaluate(a).sub(p).lensq() ? b : a);
	}
	slice(t0: number, t1: number) {
		return new ellipseArc(this.frame, this.theta0 + t0 * this.sweep, (t1 - t0) * this.sweep);
	}
	transform(m: float2x3) {
		const	[frame, theta0] = ellipseAxes(m.mulAffine(this.frame), this.theta0);
		return new ellipseArc(frame, theta0, this.sweep);
	}
}

/** For any frame (a sheared one too), the same ellipse with the frame's columns turned onto its perpendicular axes, and an
 *  angle theta in the frame's unit circle turned to match, so that the frames take their angles to the same point */
export function ellipseAxes(frame: float2x3, theta: number): [float2x3, number] {
	const	x = frame.x, y = frame.y, phi = Math.atan2(2 * x.dot(y), x.lensq() - y.lensq()) / 2, c = Math.cos(phi), s = Math.sin(phi);
	return [float2x3(x.scale(c).add(y.scale(s)), y.scale(c).sub(x.scale(s)), frame.z), theta - phi];
}

//-----------------------------------------------------------------------------
//	beziers
//-----------------------------------------------------------------------------

// spline()'s polynomial form needs ring coefficients, so a curve of curves gets never. A conditional return type rather than a
// `this` parameter, which would stop spline() being called on a bezier2 | bezier3 (the two `this` types get intersected)
type polynomialOf<T> = T extends coeffOps<T> ? Polynomial<T> : never;
// bezier2 and bezier3 gate bounds and closestParam with structural `this` types, the same in both, so a call on a bezier2 | bezier3
// works: TypeScript intersects the `this` types of a union's methods, and bezier2<…> & bezier3<…> could be neither

// Beziers only need their control points to form a vector space, and form one themselves, so they nest: bezier3<bezier2<float3>>
export class bezier2<T extends groupOps<T>> extends shape<T> implements groupOps<bezier2<T>> {
	constructor(public c0: T, public c1: T, public c2: T) { super(); }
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
	bounds(this: curve<vector<T>> & {control: vector<T>[]}): extentOf<T>			{ return extent(this.control); }
	closestParam(this: normedCurve & {spline(): polynomialOf<vector<T>>}, q: vector<T>)	{ return closestOnPolynomial(this.spline(), q).t; }
}

export class bezier3<T extends groupOps<T>> extends shape<T> implements groupOps<bezier3<T>> {
	constructor(public c0: T, public c1: T, public c2: T, public c3: T) { super(); }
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
	bounds(this: curve<vector<T>> & {control: vector<T>[]}): extentOf<T>			{ return extent(this.control); }
	closestParam(this: normedCurve & {spline(): polynomialOf<vector<T>>}, q: vector<T>)	{ return closestOnPolynomial(this.spline(), q).t; }
}

//-----------------------------------------------------------------------------
//	splines (sequence of connected lines or beziers)
//-----------------------------------------------------------------------------

abstract class spline<T extends groupOps<T>, S extends curve<T>> implements curve<T> {
	constructor(public control: T[]) {}
	create(control: T[]): this {
		return new (this.constructor as new (conttrol: T[]) => this)(control);
	}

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
	abstract slice(t0: number, t1: number): spline<T, S>;

	//slice(t0: number, t1: number) {
	//	const t0a = t0 * this.length, i0 = Math.floor(t0a);
	//	const t1a = t1 * this.length, i1 = Math.floor(t1a);
	//	if (i0 === i1) {
	//		const b0 = this.get(i0).slice(t0a - i0, t1a - i0);
	//		return this.create(b0.control);
	//	}
	//	const b0 = this.get(i0).slice(t0a - i0, 1);
	//	const b1 = this.get(i1).slice(0, t1a - i1);
	//	return this.create(...b0, ...this.control.slice((i0 + 1) * 2, i1 * 2), ...b1);
	//}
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
		return new polygon([p0, ...this.control.slice(i0 + 1, i1 + 1), p1]);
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

	winding(p: T): number {
		const {pts, q} = this.flatten(p);
		return polygonWinding(q, pts);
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

// The parameter in [0, 1] of the point of the polynomial curve s nearest p, and its squared distance, made from dot products of s's
// coefficients: a product of vector polynomials is trimmed at an absolute epsilon, which leaves nothing of a curve a few millionths long
function closestOnPolynomial<T extends vops<T>>(s: Polynomial<T>, p: T) {
	const	a		= s.sub(p).c;
	const	d		= Array<number>(2 * a.length - 1).fill(0);
	a.forEach((ai, i) => a.forEach((aj, j) => d[i + j] += ai.dot(aj)));
	const	dist	= Polynomial(d);
	const	t		= [0, 1, ...dist.deriv().realRoots().filter(t => t > 0 && t < 1)].reduce((a, b) => dist.evaluate(b) < dist.evaluate(a) ? b : a);
	return {t, distSq: dist.evaluate(t)};
}

// The parameter of the point of a quadratic or cubic Bezier nearest p, and its squared distance
export function bezierClosest(p: float2, bez: bezier2<float2> | bezier3<float2>) {
	return closestOnPolynomial(bez.spline(), p);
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


//-----------------------------------------------------------------------------
//	3D
//-----------------------------------------------------------------------------

import real from '@isopodlabs/maths/real';
import { float3, float3x4, extent, extentV, type extentOf } from './vector.js';

type Interval = real.extent;
const Interval = (a: number, b: number) => new real.extent(a, b);

/** Where a ray o + s d (s > 0) meets a surface: how far along, and the surface's parameters there */
export interface RayHit {s: number, uv: float2}

export interface surfaceI<T extends groupOps<T>> {
	evaluate(uv: float2): T;
	du(uv: float2): T;
	dv(uv: float2): T;
	closestParam(q: T): float2;
	bounds(): extentOf<T>;
	rayHits(o: T, d: T): RayHit[];
}
export abstract class surface<T extends groupOps<T>> implements surfaceI<T> {
	abstract evaluate(uv: float2): T;
	abstract du(uv: float2): T;
	abstract dv(uv: float2): T;
	abstract closestParam(q: T): float2;
	abstract bounds(): extentOf<T>;
	abstract rayHits(o: T, d: T): RayHit[];

	closestPoint(q: T): T				{ return this.evaluate(this.closestParam(q)); }
	distanceSq(this: surface<vector<T>>, p: vector<T>): number 	{ return distanceSqTo(this, p); }
	distanceToPoint(this: surface<vector<T>>, p: vector<T>): number	{ return Math.sqrt(this.distanceSq(p)); }
}

/** The parameters of s nearest p, from uv: Gauss-Newton on the distance, each step halved until it brings the point nearer (a full
 *  step overshoots where p is far off a curved surface), and damped so that a parameter s does not depend on (at a pole) stays put */
export function nearestParam<V extends vops<V>>(s: Pick<surfaceI<V>, 'evaluate' | 'du' | 'dv'>, p: V, uv: float2): float2 {
	const	off	= (q: float2) => s.evaluate(q).sub(p).lensq();
	let		d	= off(uv);
	for (let i = 0; i < 32 && d > 0; i++) {
		const	r		= p.sub(s.evaluate(uv)), su = s.du(uv), sv = s.dv(uv);
		const	damp	= 1e-14 * (su.lensq() + sv.lensq()), a = su.lensq() + damp, b = su.dot(sv), c = sv.lensq() + damp, det = a * c - b * b;
		const	step	= float2((c * su.dot(r) - b * sv.dot(r)) / det, (a * sv.dot(r) - b * su.dot(r)) / det);
		let		f		= 1;
		while (f > 1e-9 && !(off(uv.add(step.scale(f))) < d))
			f /= 2;
		if (f <= 1e-9 || step.lensq() * f * f <= 1e-30)
			break;
		uv	= uv.add(step.scale(f));
		d	= off(uv);
	}
	return uv;
}

//-----------------------------------------------------------------------------
//	bezier patch
//-----------------------------------------------------------------------------
export type bezier<T extends groupOps<T>> = bezier2<T> | bezier3<T>;

/** A tensor-product patch over the unit square: a bezier in v whose control points are beziers in u */
export class bezierPatch<T extends vops<T>> extends surface<T> {
	constructor(public rows: bezier<bezier<T>>) { super(); }
	evaluate(uv: float2)	{ return this.rows.evaluate(uv.y).evaluate(uv.x); }
	du(uv: float2)			{ return this.rows.evaluate(uv.y).tangent(uv.x); }
	dv(uv: float2)			{ return this.rows.tangent(uv.y).evaluate(uv.x); }
	get control(): T[]		{ return this.rows.control.flatMap(row => row.control); }
	// the curve across it at v, and down it at u
	isoU(v: number)			{ return this.rows.evaluate(v); }
	isoV(u: number)			{ return this.rows.map(row => row.evaluate(u)); }
	map<U extends vops<U>>(f: (c: T) => U) { return new bezierPatch(this.rows.map(row => row.map(f))); }
	transform(this: bezierPatch<float3>, m: float3x4)	{ return this.map(c => m.mulPos(c)); }
	/** The part of it over r, as a patch over the unit square; it lies in the hull of its control points */
	slice(r: float2.extent) { return new bezierPatch(this.rows.slice(r.min.y, r.max.y).map(row => row.slice(r.min.x, r.max.x))); }

	/** The parameters nearest p: from the nearest of a 9 x 9 grid, refined by nearestParam; they may be off the square */
	closestParam(p: T): float2 {
		const	grid	= Array.from({length: 81}, (_, k) => float2((k % 9) / 8, Math.floor(k / 9) / 8));
		return nearestParam(this, p, grid.reduce((best, g) => this.evaluate(g).sub(p).lensq() < this.evaluate(best).sub(p).lensq() ? g : best));
	}
	bounds()	{ return extent(this.control); }
	// the ray is where two planes through it meet: the patch's distances from them are a patch in the plane, whose zeros
	// lie in the pieces whose control hull holds the origin. Those are split down until small, then solved by Newton
	rayHits(o: T, d: T): RayHit[] {
		const	e1		= d.perp(), e2 = normalise(d.cross(e1));
		const	g		= this.map(c => float2(e1.dot(c.sub(o)), e2.dot(c.sub(o))));
		const	scale	= float2.extent.from(g.control).size().len();
		const	unit	= new float2.extent(float2(0, 0), float2(1, 1)), origin = float2(0, 0), slack = float2(1e-12, 1e-12).scale(scale);
		// a ray just past an edge still crosses an edge cell's hull, and Newton finds where it meets the patch continued
		const	onto	= unit.grow(float2(1e-9, 1e-9));
		const	out: RayHit[] = [];
		const	solve	= (uv: float2) => {
			for (let i = 0; i < 16 && g.evaluate(uv).len() > 1e-14 * scale; i++) {
				const	r	= g.evaluate(uv), gu = g.du(uv), gv = g.dv(uv), det = gu.cross(gv);
				if (!det)
					break;
				uv = uv.sub(float2(r.cross(gv), gu.cross(r)).scale(1 / det));
			}
			const	s	= d.dot(this.evaluate(uv).sub(o)) / d.lensq();
			if (s > 0 && g.evaluate(uv).len() <= 1e-9 * scale && onto.contains(uv) && !out.some(h => h.uv.sub(uv).len() < 1e-6))
				out.push({s, uv});
		};
		const	recurse	= (r: float2.extent) => {
			// with slack, since a hit on a cell's edge (the patch's edge) puts the origin on the hull's, where rounding drops it
			if (!float2.extent.from(g.slice(r).control).grow(slack).contains(origin))
				return;
			const	size	= r.size();
			if (Math.max(size.x, size.y) < 1e-3) {
				solve(r.centre());
			} else if (size.x >= size.y) {
				const	m	= (r.min.x + r.max.x) / 2;
				recurse(new float2.extent(r.min, float2(m, r.max.y)));
				recurse(new float2.extent(float2(m, r.min.y), r.max));
			} else {
				const	m	= (r.min.y + r.max.y) / 2;
				recurse(new float2.extent(r.min, float2(r.max.x, m)));
				recurse(new float2.extent(float2(r.min.x, m), r.max));
			}
		};
		recurse(unit);
		return out;
	}

}

/** Where on a 2D patch p is, or undefined if it is not on it */
export function bezierPatchFind(patch: bezier<bezier<float2>>, p: float2): float2 | undefined {
	const	b	= new bezierPatch(patch), t = b.closestParam(p), e = 1e-6;
	return t.x >= -e && t.y >= -e && t.x <= 1 + e && t.y <= 1 + e && b.evaluate(t).sub(p).len() < 1e-3 * (1 + p.len()) ? t : undefined;
}

const reaches	= (a: number, b: number, x: number) => Math.ceil((a - x) / TAU) <= Math.floor((b - x) / TAU);
const cosI		= (a: number, b: number) => Interval(
	reaches(a, b, Math.PI) ? -1 : Math.min(Math.cos(a), Math.cos(b)),
	reaches(a, b, 0) ? 1 : Math.max(Math.cos(a), Math.cos(b))
);
const sinI		= (a: number, b: number) => cosI(a - Math.PI / 2, b - Math.PI / 2);
const wrap		= (a: number, u0: number) => u0 + ((a - u0) % TAU + TAU) % TAU;
// the roots of A s² + 2B s + C
const quadratic	= (A: number, B: number, C: number) => Polynomial([C, 2 * B, A]).realRoots();
const box3		= (x: Interval, y: Interval, z: Interval) => new float3.extent(float3(x.min, y.min, z.min), float3(x.max, y.max, z.max));
const square	= (a: float3, b: float3) => Math.abs(a.dot(b)) <= 1e-12 * a.len() * b.len();
const level		= (a: float3, b: float3) => Math.abs(a.len() - b.len()) <= 1e-12 * Math.max(a.len(), b.len());
// a frame whose columns are square to each other and of one length: a rotation, a uniform scale and a move
const similar	= (m: float3x4) => square(m.x, m.y) && square(m.y, m.z) && square(m.z, m.x) && level(m.x, m.y) && level(m.y, m.z);

/** A unit shape in its own space, as affine3d places it */
export interface unit3d extends Pick<surfaceI<float3>, 'evaluate' | 'du' | 'dv'> {
	kind: 'sphere' | 'cylinder' | 'cone';
	box(r: float2.extent): float3.extent;		// holding the image of r
	roots(o: float3, d: float3): number[];		// where o + s d meets it
	param(q: float3, u0: number): float2;			// of the point of it nearest q, an angle u taken into [u0, u0 + 2π)
	keeps(frame: float3x4): boolean;				// whether frame takes the point nearest q to the point nearest q's image
}

/** The unit sphere, over longitude u and latitude v in [-π/2, π/2] */
export const SPHERE: unit3d = {
	kind:		'sphere',
	evaluate:	({x: u, y: v}) => float3(Math.cos(v) * Math.cos(u), Math.cos(v) * Math.sin(u), Math.sin(v)),
	du:			({x: u, y: v}) => float3(-Math.cos(v) * Math.sin(u), Math.cos(v) * Math.cos(u), 0),
	dv:			({x: u, y: v}) => float3(-Math.sin(v) * Math.cos(u), -Math.sin(v) * Math.sin(u), Math.cos(v)),
	box:		r => {
		const	cv = cosI(r.min.y, r.max.y);
		return box3(cv.mul(cosI(r.min.x, r.max.x)), cv.mul(sinI(r.min.x, r.max.x)), sinI(r.min.y, r.max.y));
	},
	roots:	(o, d) => quadratic(d.lensq(), o.dot(d), o.lensq() - 1),
	// latitude by atan2, not asin, which loses half its digits near a pole
	param:	(q, u0) => float2(wrap(Math.atan2(q.y, q.x), u0), Math.atan2(q.z, Math.hypot(q.x, q.y))),
	keeps:	similar,
};

/** x² + y² = 1, over angle u and height v */
export const CYLINDER: unit3d = {
	kind:		'cylinder',
	evaluate:	({x: u, y: v}) => float3(Math.cos(u), Math.sin(u), v),
	du:			({x: u}) => float3(-Math.sin(u), Math.cos(u), 0),
	dv:			() => float3(0, 0, 1),
	box:		r => box3(cosI(r.min.x, r.max.x), sinI(r.min.x, r.max.x), Interval(r.min.y, r.max.y)),
	roots:	(o, d) => quadratic(d.x * d.x + d.y * d.y, o.x * d.x + o.y * d.y, o.x * o.x + o.y * o.y - 1),
	param:	(q, u0) => float2(wrap(Math.atan2(q.y, q.x), u0), q.z),
	keeps:	m => square(m.x, m.y) && level(m.x, m.y) && square(m.z, m.x) && square(m.z, m.y),
};

/** x² + y² = z², over angle u and height v (which is also the radius there): both nappes, the lower one where v < 0 */
export const CONE: unit3d = {
	kind:		'cone',
	evaluate:	({x: u, y: v}) => float3(v * Math.cos(u), v * Math.sin(u), v),
	du:			({x: u, y: v}) => float3(-v * Math.sin(u), v * Math.cos(u), 0),
	dv:			({x: u}) => float3(Math.cos(u), Math.sin(u), 1),
	box:		r => {
		const	h = Interval(r.min.y, r.max.y);
		return box3(h.mul(cosI(r.min.x, r.max.x)), h.mul(sinI(r.min.x, r.max.x)), h);
	},
	roots:	(o, d) => quadratic(d.x * d.x + d.y * d.y - d.z * d.z, o.x * d.x + o.y * d.y - o.z * d.z, o.x * o.x + o.y * o.y - o.z * o.z),
	// in the half plane through the axis and q, the nearer of the two lines the cone meets it in: up at u, or down at u + π
	param:	(q, u0) => {
		const	r = Math.hypot(q.x, q.y), up = Math.max(0, (r + q.z) / 2), down = Math.max(0, (r - q.z) / 2), a = Math.atan2(q.y, q.x);
		return (r - up) ** 2 + (q.z - up) ** 2 <= (r - down) ** 2 + (q.z + down) ** 2 ? float2(wrap(a, u0), up) : float2(wrap(a + Math.PI, u0), -down);
	},
	keeps:	similar,
};

/**
 * A unit shape placed by an affine map: the spheres, cylinders and cones of a solid, and their stretched forms. The unit square
 * of (u, v) spans the rectangle span of the shape's own parameters
 */
export class affine3d extends surface<float3> {
	private readonly keeps: boolean;
	constructor(readonly shape: unit3d, readonly frame: float3x4, readonly span: float2.extent, readonly iframe = frame.inverse()) {
		super();
		this.keeps = shape.keeps(frame);
	}
	/** the affine map from (u, v) to the shape's own parameters */
	get uvFrame()					{ return float2x3.toBox(this.span); }
	private local(uv: float2)		{ return this.span.min.add(uv.mul(this.span.size())); }
	private uv(q: float2)			{ return q.sub(this.span.min).div(this.span.size()); }
	evaluate(uv: float2)			{ return this.frame.mulPos(this.shape.evaluate(this.local(uv))); }
	du(uv: float2)					{ return this.frame.mulDir(this.shape.du(this.local(uv))).scale(this.span.size().x); }
	dv(uv: float2)					{ return this.frame.mulDir(this.shape.dv(this.local(uv))).scale(this.span.size().y); }
	bounds()						{ return this.frame.transformExtent(this.shape.box(this.span)); }
	slice(r: float2.extent)			{ return new affine3d(this.shape, this.frame, new float2.extent(this.local(r.min), this.local(r.max)), this.iframe); }
	transform(m: float3x4)			{ return new affine3d(this.shape, m.mulAffine(this.frame), this.span, this.iframe.mulAffine(m.inverse())); }
	// the unit shape's nearest point, refined where the frame does not keep nearest points
	closestParam(p: float3) {
		const	uv = this.uv(this.shape.param(this.iframe.mulPos(p), this.span.min.x));
		return this.keeps ? uv : nearestParam(this, p, uv);
	}
	// an affine map keeps a ray's parameter, so the unit shape's roots are the surface's
	rayHits(o: float3, d: float3): RayHit[] {
		const	uo	= this.iframe.mulPos(o), ud = this.iframe.mulDir(d);
		return this.shape.roots(uo, ud).filter(s => s > 0)
			.map(s => ({s, uv: this.uv(this.shape.param(uo.add(ud.scale(s)), this.span.min.x))}))
			.filter(h => inUnit(h.uv));
	}
}

/** A flat surface, o + u x + v y over the unit square of (u, v). Its frame's z is x × y, so that the inverse projects onto it */
export class parallelogram3d extends surface<float3> {
	readonly frame:		float3x4;
	readonly iframe:	float3x4;
	constructor(o: float3, x: float3, y: float3) {
		super();
		this.frame	= float3x4(x, y, x.cross(y), o);
		this.iframe	= this.frame.inverse();
	}
	/** o + s a + t b for (s, t) in r */
	static over(o: float3, a: float3, b: float3, r: float2.extent) {
		const	size = r.size();
		return new parallelogram3d(o.add(a.scale(r.min.x)).add(b.scale(r.min.y)), a.scale(size.x), b.scale(size.y));
	}
	evaluate(uv: float2)		{ return this.frame.mulPos(float3.extend(uv)); }
	du()						{ return this.frame.x; }
	dv()						{ return this.frame.y; }
	closestParam(p: float3)		{ const q = this.iframe.mulPos(p); return float2(q.x, q.y); }
	bounds()					{ return this.frame.transformExtent(new float3.extent(float3(0, 0, 0), float3(1, 1, 0))); }
	slice(r: float2.extent)		{ return parallelogram3d.over(this.frame.w, this.frame.x, this.frame.y, r); }
	transform(m: float3x4)		{ return new parallelogram3d(m.mulPos(this.frame.w), m.mulDir(this.frame.x), m.mulDir(this.frame.y)); }
	// a ray along the plane has s infinite or NaN, and no uv in the square
	rayHits(o: float3, d: float3): RayHit[] {
		const	uo = this.iframe.mulPos(o), ud = this.iframe.mulDir(d), s = -uo.z / ud.z, uv = float2(uo.x + s * ud.x, uo.y + s * ud.y);
		return s > 0 && inUnit(uv) ? [{s, uv}] : [];
	}
}
