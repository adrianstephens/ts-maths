import { assert, test } from './test';
import { float2, float3, float2x3, float3x4 } from '../dist/vector';
import { bezier2, bezier3, bezierSpline2, bezierSpline3, bezierPatch, bezierPatchFind, polygon, reduce_spline, circle, ellipse, ellipseArc, affine3d, parallelogram3d, SPHERE, CYLINDER, CONE, type shape, type patchRow } from '../dist/geometry';

const cubics = [
	new bezier3(float2(297, 511), float2(234, 511), float2(151, 462), float2(151, 364)),	// quarter arc
	new bezier3(float2(0, 0), float2(100, 100), float2(0, 100), float2(100, 0)),		// crossed handles
	new bezier3(float2(0, 0), float2(50, 80), float2(50, -80), float2(100, 0)),			// two inflections
	new bezier3(float2(-737, 462), float2(-737, 610), float2(-647, 469), float2(-774, 469)),	// loop
	new bezier3(float2(0, 0), float2(10, 0), float2(90, 0), float2(100, 0)),			// straight
];

test('bezier3.spline matches evaluate', () => {
	for (const c of cubics) {
		const s = c.spline();
		for (const t of [0, 0.3, 0.8, 1])
			assert(s.evaluate(t).sub(c.evaluate(t)).len() < 1e-9);
	}
});

test('reduce_spline returns a whole spline from c0 to c3', () => {
	for (const c of cubics) {
		const r = reduce_spline(c, 100, 1);
		assert(r.control[0] === c.c0 && r.control[r.control.length - 1] === c.c3 && Number.isInteger(r.length));
	}
});

test('polygon.convexInside, in 2D and flattened from a planar 3D polygon', () => {
	const sq = new polygon([float2(0, 0), float2(2, 0), float2(2, 2), float2(0, 2)]);
	assert(sq.convexInside(float2(1, 1)) && !sq.convexInside(float2(3, 1)));
	const sq3 = new polygon([float3(0, 0, 1), float3(2, 0, 1), float3(2, 2, 1), float3(0, 2, 1)]);
	assert(sq3.convexInside(float3(1, 1, 1)) && !sq3.convexInside(float3(3, 1, 1)));
});

test('a quadratic or a cubic finds its own nearest point', () => {
	for (const c of [new bezier2(float2(0, 0), float2(50, 100), float2(100, 0)), cubics[0], cubics[2]])
		for (const t of [0.1, 0.4, 0.75]) {
			const p = c.evaluate(t);
			assert(c.distanceSq(p) < 1e-9 && c.evaluate(c.closestParam(p)).sub(p).len() < 1e-4);
		}
});

test('beziers are shapes: closestParam finds the nearest point in 3D, on the curve or off it', () => {
	const shapes: shape<float3>[] = [
		new bezier2(float3(0, 0, 0), float3(50, 100, 20), float3(100, 0, -30)),
		new bezier3(float3(0, 0, 0), float3(30, 80, 10), float3(70, -40, 50), float3(100, 0, 0)),
	];
	for (const b of shapes) {
		for (const t of [0.1, 0.4, 0.75])
			assert(b.evaluate(b.closestParam(b.evaluate(t))).sub(b.evaluate(t)).len() < 1e-4);
		const p = float3(40, 70, -20), d = b.evaluate(b.closestParam(p)).sub(p).len();
		assert(Array.from({length: 1001}, (_, i) => b.evaluate(i / 1000).sub(p).len()).every(s => s >= d - 1e-9));
	}
});

// a bicubic patch from its 16 control points, row by row from v = 0
const patchOf = (c: (k: number) => float2) => new bezierPatch(new bezier3(...[0, 1, 2, 3].map(j =>
	new bezier3(c(4 * j), c(4 * j + 1), c(4 * j + 2), c(4 * j + 3))) as [bezier3<float2>, bezier3<float2>, bezier3<float2>, bezier3<float2>]));
const even = patchOf(k => float2((k & 3) * 10, (k >> 2) * 20));
const bent = patchOf(k => float2((k & 3) * 10 + Math.sin(k) * 7, (k >> 2) * 20 + Math.cos(k * 3) * 5));

test('bezierPatch is bilinear on an even grid, and its iso curves and tangents agree with evaluate', () => {
	assert(even.evaluate(float2(0.3, 0.7)).sub(float2(9, 42)).len() < 1e-9);
	const h = 1e-6, uv = float2(0.4, 0.65), at = (u: number, v: number) => bent.evaluate(float2(u, v));
	assert(bent.isoU(uv.y).evaluate(uv.x).sub(bent.evaluate(uv)).len() < 1e-9 && bent.isoV(uv.x).evaluate(uv.y).sub(bent.evaluate(uv)).len() < 1e-9);
	assert(bent.du(uv).sub(at(uv.x + h, uv.y).sub(at(uv.x - h, uv.y)).scale(0.5 / h)).len() < 1e-4);
	assert(bent.dv(uv).sub(at(uv.x, uv.y + h).sub(at(uv.x, uv.y - h)).scale(0.5 / h)).len() < 1e-4);
	assert(at(1, 0).sub(bent.control[3]).len() < 1e-9 && at(0, 1).sub(bent.control[12]).len() < 1e-9);
});

test('bezierPatch slices and maps, and finds the parameters of its points', () => {
	const r = new float2.extent(float2(0.2, 0.5), float2(0.7, 0.9)), part = bent.slice(r), uv = float2(0.3, 0.6);
	assert(part.evaluate(uv).sub(bent.evaluate(r.min.add(r.size().mul(uv)))).len() < 1e-9);
	const lifted = bent.map(c => float3(c.x, c.y, c.x * 0.1));
	assert(Math.abs(lifted.evaluate(uv).z - lifted.evaluate(uv).x * 0.1) < 1e-12);
	for (const q of [float2(0.1, 0.9), float2(0.55, 0.35), float2(1, 0)])
		assert(bent.closestParam(bent.evaluate(q)).sub(q).len() < 1e-9 && lifted.closestParam(lifted.evaluate(q)).sub(q).len() < 1e-9);
	assert(bezierPatchFind(bent.rows, bent.evaluate(float2(0.55, 0.35)))!.sub(float2(0.55, 0.35)).len() < 1e-9);
	assert(bezierPatchFind(bent.rows, float2(500, 500)) === undefined);
});

// a ray just past an edge crosses an edge cell's hull, and one through the edge puts the origin on the hull's edge
// a map that shears and mirrors, under which nearest points do not carry across
const sheared	= float2x3(float2(2, 0.5), float2(0.7, -1.2), float2(3, -1));
const probes	= [float2(0, 0), float2(5, 4), float2(-3, 2), float2(8, -6), float2(2.5, -0.5)];
// whether t is the nearest point of s to p, against samples of the whole of it
const nearest	= (s: shape<float2>, p: float2, t: number) => Array.from({length: 4001}, (_, i) => s.evaluate(i / 4000).sub(p).len()).every(d => d >= s.evaluate(t).sub(p).len() - 1e-9);

test('an affine image of a circle, an ellipse or an arc of one is an arc on its ellipse\'s own axes', () => {
	for (const s of [new circle(float2(1, 2), 3), new ellipse(float2(-1, 0), float2(4, 1.5)), new ellipse(float2(-1, 0), float2(4, 1.5)).slice(0.1, 0.45)]) {
		const image = s.transform(sheared);
		assert(image instanceof ellipseArc, `${s.constructor.name} maps to an ellipseArc`);
		const {x, y} = (image as ellipseArc).frame;
		assert(Math.abs(x.dot(y)) < 1e-12 * x.len() * y.len(), `its axes are perpendicular: ${x.dot(y)}`);
		for (let k = 0; k <= 16; k++)
			assert(image.evaluate(k / 16).sub(sheared.mulPos(s.evaluate(k / 16))).len() < 1e-9, `${s.constructor.name} at ${k / 16} maps to the image's point there`);
		for (const p of probes)
			assert(nearest(image, p, image.closestParam(p)), `${s.constructor.name}'s image finds the nearest point to ${p}`);
	}
});

test('an affine image of a bezier finds its nearest points, which the bezier\'s own carried across are not', () => {
	const b = new bezier3(float2(0, 0), float2(1, 3), float2(3, -2), float2(4, 1)), image = b.transform(sheared);
	for (const p of probes)
		assert(nearest(image, p, image.closestParam(p)), `nearest to ${p}`);
	assert(probes.some(p => !nearest(image, p, b.closestParam(sheared.inverse().mulPos(p)))), 'the bezier\'s own nearest points would be wrong');
});

test('affine3d finds the nearest point, under a frame that keeps nearest points or one that does not', () => {
	const r = (x0: number, y0: number, x1: number, y1: number) => new float2.extent(float2(x0, y0), float2(x1, y1));
	const turn = float3x4(float3(0, 0.6, 0.8), float3(0, -0.8, 0.6), float3(1, 0, 0), float3(0.5, -1, 2));
	const stretch = float3x4(float3(2, 0.3, 0), float3(-0.4, 1, 0.5), float3(0.2, 0, 0.7), float3(1, 2, -1));
	const near = float3(1.1, 1.7, -0.4), far = float3(4, -2, 3);
	for (const [name, shape, span] of [['sphere', SPHERE, r(0, -1.5, 6.2, 1.5)], ['cylinder', CYLINDER, r(0, -3, 6.2, 3)], ['cone', CONE, r(0, 0.2, 6.2, 3)]] as const) {
		for (const frame of [turn.scale(1.5), stretch]) {
			const s = new affine3d(shape, frame, span);
			for (const p of [near, far, s.evaluate(float2(0.3, 0.6))]) {
				const best = Array.from({length: 201 * 201}, (_, k) => s.evaluate(float2((k % 201) / 200, Math.floor(k / 201) / 200)).sub(p).len()).reduce((a, b) => Math.min(a, b));
				const got = s.closestPoint(p).sub(p).len();
				assert(got <= best + 1e-9, `${name}: the nearest point to ${p} is ${got} off, a grid point ${best}`);
			}
		}
	}
	// a point of the cone's lower nappe is its own nearest point, not the one opposite it
	const q = float3(-0.3, 0.4, -0.5), cone = new affine3d(CONE, float3x4.identity(), r(0, -1, 6.3, 1));
	assert(cone.closestPoint(q).sub(q).len() < 1e-12, `a point on the lower nappe: ${cone.closestPoint(q)}`);
});

test('parallelogram3d: nearest points, ray hits, slices and images, under a shearing map', () => {
	const shear = float3x4(float3(2, 0.3, 0), float3(-0.4, 1, 0.5), float3(0.2, 0, 0.7), float3(1, 2, -1));
	const flat = parallelogram3d.over(float3(1, 0, 0), float3(0, 1, 0), float3(0.3, 0, 1), new float2.extent(float2(-2, -1), float2(3, 2))).transform(shear);
	const n = flat.frame.z, unit = n.scale(1 / n.len());
	for (const uv of [float2(0.3, 0.6), float2(-0.5, 1.2), float2(1, 0)]) {
		const on = flat.evaluate(uv), p = on.add(unit.scale(0.7));
		assert(flat.closestParam(p).sub(uv).len() < 1e-12, `the nearest point to one ${0.7} off ${uv} is its foot: ${flat.closestParam(p)}`);
		const d = float3(0.3, -0.5, 0.2).sub(unit), hits = flat.rayHits(on.sub(d.scale(3)), d);
		const inside = uv.x >= 0 && uv.x <= 1 && uv.y >= 0 && uv.y <= 1;
		assert(inside ? hits.length === 1 && hits[0].uv.sub(uv).len() < 1e-12 && Math.abs(hits[0].s - 3) < 1e-12 : !hits.length, `a ray through ${uv}: ${hits.map(h => h.uv)}`);
		const b = flat.bounds().grow(float3(1e-12, 1e-12, 1e-12));
		assert(!inside || b.contains(on), `${uv} is within its bounds`);
	}
	const twice = flat.slice(new float2.extent(float2(0, 0.5), float2(0.5, 1))).slice(new float2.extent(float2(0.5, 0), float2(1, 0.5)));
	assert(twice.evaluate(float2(0.2, 0.9)).sub(flat.evaluate(float2(0.3, 0.725))).len() < 1e-12, 'slices nest');
	assert(!flat.rayHits(flat.evaluate(float2(0.5, 0.5)).add(unit), flat.frame.x).length, 'a ray along it misses');
});

test('extents meet within a tolerance, and includes keeps the far edges contains leaves out', () => {
	const a = new float2.extent(float2(0, 0), float2(1, 1)), b = new float2.extent(float2(1.1, 0), float2(2, 1));
	assert(!a.overlaps(b) && a.overlaps(b, 0.1) && !a.overlaps(b, 0.09), 'two squares 0.1 apart');
	const c = new float3.extent(float3(0, 0, 0), float3(1, 1, 1)), d = new float3.extent(float3(0, 0, 1.2), float3(1, 1, 2));
	assert(!c.overlaps(d) && c.overlaps(d, 0.2) && !c.overlaps(d, 0.19), 'two cubes 0.2 apart');
	assert(a.includes(float2(1, 1)) && !a.contains(float2(1, 1)) && a.includes(float2(0, 0.5)) && !a.includes(float2(1.01, 0.5)), 'a far corner');
});

test('bezierPatch rayHits finds where a ray meets it, and nowhere past its edges', () => {
	const h = [0, 0.6, 0.6, 0], hill = even.map(c => {
		const i = c.x / 10, j = c.y / 20;
		return float3(i / 3, j / 3, 3 * h[i] * h[j] + 0.3 * Math.sin(i + 2 * j));
	});
	for (let k = 0; k < 200; k++) {
		const t = (k + 0.5) / 200, edge = [float2(t, 0), float2(t, 1), float2(0, t), float2(1, t)][k % 4], past = edge.add(edge.sub(float2(0.5, 0.5)).scale(4e-4));
		for (const q of [float2(t, (k * 0.37) % 1), edge, past]) {
			const d = float3(Math.sin(k), Math.cos(2 * k), -1), hits = hill.rayHits(hill.evaluate(q).sub(d.scale(10)), d);
			assert(q === past || hits.some(h => h.uv.sub(q).len() < 1e-6), `a ray through ${q} hits there`);
			assert(hits.every(h => h.uv.x >= -1e-9 && h.uv.x <= 1 + 1e-9 && h.uv.y >= -1e-9 && h.uv.y <= 1 + 1e-9), `a ray through ${q} hits only the patch: ${hits.map(h => h.uv)}`);
		}
	}
});

test('beziers nest: a cubic of quadratics evaluates as a tensor product', () => {
	const q = (k: number) => new bezier2(float3(k, 0, 1), float3(k, 5, k * k), float3(k * 2, 10, -k));
	const n = new bezier3(q(0), q(1), q(2), q(3));
	const [u, v] = [0.3, 0.8];
	const b3 = [(1 - u) ** 3, 3 * u * (1 - u) ** 2, 3 * u * u * (1 - u), u ** 3], b2 = [(1 - v) ** 2, 2 * v * (1 - v), v * v];
	const direct = [n.c0, n.c1, n.c2, n.c3].reduce((a, c, i) => a.add([c.c0, c.c1, c.c2].reduce((a, k, j) => a.add(k.scale(b3[i] * b2[j])), float3(0, 0, 0))), float3(0, 0, 0));
	assert(n.evaluate(u).evaluate(v).sub(direct).len() < 1e-9);
	const halves = n.splitAt(0.4);
	assert(halves.get(1).evaluate(0.5).evaluate(v).sub(n.evaluate(0.7).evaluate(v)).len() < 1e-9);
});

test('a spline slices open, open or closed, within a piece, across pieces, to its end and round its seam', () => {
	const	pts = [float2(0, 0), float2(1, 2), float2(3, 2), float2(4, 0), float2(6, 1), float2(7, 3), float2(9, 2)];
	const	near = (a: float2, b: float2) => a.sub(b).len() < 1e-9;
	const	open = [[0.1, 0.2], [0.1, 0.9], [0.3, 1], [0, 1], [0.5, 0.75]];
	for (const [s, ranges] of [
		[new bezierSpline2(pts.slice(0, 5)), open],
		[new bezierSpline3(pts), open],
		[new polygon(pts, false), open],
		[new polygon(pts), [...open, [0.8, 1.3]]],
		[new bezierSpline3(pts.slice(0, 6), true), [...open, [0.7, 1.4]]],
	] as const) {
		const	name = `${s.closed ? 'closed' : 'open'} ${s.constructor.name}`;
		assert(near(s.evaluate(1), s.control[s.closed ? 0 : s.control.length - 1]), `${name} ends`);
		for (const [t0, t1] of ranges) {
			const	c = s.slice(t0, t1);
			assert(!c.closed && near(c.evaluate(0), s.evaluate(t0)) && near(c.evaluate(1), s.evaluate(t1)), `${name} ${t0}..${t1} ends`);
			for (let k = 1; k < 8; k++) {
				const	p = c.evaluate(k / 8), t = s.closestParam(p), r = (t - t0 + 1) % 1;
				assert(near(s.evaluate(t), p) && (r < t1 - t0 + 1e-9 || r > 1 - 1e-9), `${name} ${t0}..${t1} at ${k / 8}`);
			}
		}
	}
	assert(new bezierSpline3(pts).slice(0, 0.5).length === 1 && new polygon(pts).slice(1 / 7, 3 / 7).length === 2, 'a slice ending on a join has no empty piece after it');
});

// a straight row that is not a bezier, to patch with: any curve that is a vector space and held in its control points' hull will do
class segment implements patchRow<segment, float3> {
	constructor(readonly a: float3, readonly b: float3) {}
	dup()					{ return new segment(this.a, this.b); }
	neg()					{ return new segment(this.a.neg(), this.b.neg()); }
	scale(k: number)		{ return new segment(this.a.scale(k), this.b.scale(k)); }
	add(s: segment)			{ return new segment(this.a.add(s.a), this.b.add(s.b)); }
	sub(s: segment)			{ return new segment(this.a.sub(s.a), this.b.sub(s.b)); }
	evaluate(t: number)		{ return this.a.scale(1 - t).add(this.b.scale(t)); }
	tangent()				{ return this.b.sub(this.a); }
	slice(t0: number, t1: number)	{ return new segment(this.evaluate(t0), this.evaluate(t1)); }
	get control()			{ return [this.a, this.b]; }
}

test('a patch over rows of any curve type is the surface its rows make', () => {
	const	ends	= [[float3(0, 0, 0), float3(3, 0, 1)], [float3(0, 1, 2), float3(3, 1, -1)], [float3(0, 2, 0), float3(3, 2, 1)]];
	const	ruled	= new bezierPatch(new bezier2(...ends.map(([a, b]) => new segment(a, b)) as [segment, segment, segment]));
	const	same	= new bezierPatch(new bezier2(...ends.map(([a, b]) => new bezier2(a, a.add(b).scale(0.5), b)) as [bezier2<float3>, bezier2<float3>, bezier2<float3>]));
	const	near	= (a: float3, b: float3) => a.sub(b).len() < 1e-9;
	const	part	= new float2.extent(float2(0.2, 0.1), float2(0.7, 0.8));
	for (const uv of [float2(0, 0), float2(0.3, 0.6), float2(1, 0.25), float2(0.5, 1)]) {
		assert(near(ruled.evaluate(uv), same.evaluate(uv)) && near(ruled.du(uv), same.du(uv)) && near(ruled.dv(uv), same.dv(uv)), `at ${uv.x},${uv.y}`);
		assert(near(ruled.slice(part).evaluate(uv), same.slice(part).evaluate(uv)), `sliced, at ${uv.x},${uv.y}`);
	}
	assert(near(ruled.bounds().min, same.bounds().min) && near(ruled.bounds().max, same.bounds().max), 'bounds');
	const	p = float3(1.2, 0.7, 3), o = float3(1.1, 0.9, 5), d = float3(0.1, -0.2, -1);
	assert(ruled.closestParam(p).sub(same.closestParam(p)).len() < 1e-6, 'nearest point');
	const	hits = ruled.rayHits(o, d), want = same.rayHits(o, d);
	assert(hits.length === 1 && want.length === 1 && Math.abs(hits[0].s - want[0].s) < 1e-9 && near(ruled.evaluate(hits[0].uv), o.add(d.scale(hits[0].s))), `ray hits: ${hits.length}`);
});
