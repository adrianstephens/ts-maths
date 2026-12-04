import { assert, test } from './test';
import { float2, float3 } from '../dist/vector';
import { bezier2, bezier3, bezierPatch, bezierPatchFind, bezier2Flatten, bezier3Flatten, bezierClosest, polygon, reduce_spline } from '../dist/geometry';

const cubics = [
	new bezier3(float2(297, 511), float2(234, 511), float2(151, 462), float2(151, 364)),	// quarter arc
	new bezier3(float2(0, 0), float2(100, 100), float2(0, 100), float2(100, 0)),		// crossed handles
	new bezier3(float2(0, 0), float2(50, 80), float2(50, -80), float2(100, 0)),			// two inflections
	new bezier3(float2(-737, 462), float2(-737, 610), float2(-647, 469), float2(-774, 469)),	// loop
	new bezier3(float2(0, 0), float2(10, 0), float2(90, 0), float2(100, 0)),			// straight
];

const samples = (f: (t: number) => float2, n: number) => Array.from({length: n + 1}, (_, i) => f(i / n));
function distance(c: bezier3<float2>, quads: bezier2<float2>[]) {
	const cp = samples(t => c.evaluate(t), 20000);
	return Math.sqrt(Math.max(...quads.flatMap(q => samples(t => q.evaluate(t), 32)).map(p => Math.min(...cp.map(x => x.sub(p).lensq())))));
}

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

test('polygon.inside is even-odd and convexInside needs convexity', () => {
	const dart = new polygon([float2(0, 0), float2(4, 0), float2(4, 4), float2(2, 1), float2(0, 4)]);
	assert(dart.inside(float2(1, 1)) && !dart.inside(float2(2, 3)) && !dart.inside(float2(5, 1)));
	const sq = new polygon([float2(0, 0), float2(2, 0), float2(2, 2), float2(0, 2)]);
	assert(sq.convexInside(float2(1, 1)) && !sq.convexInside(float2(3, 1)));
});

test('polygon.inside flattens a planar 3D polygon', () => {
	const sq = new polygon([float3(0, 0, 1), float3(2, 0, 1), float3(2, 2, 1), float3(0, 2, 1)]);
	assert(sq.inside(float3(1, 1, 1)) && !sq.inside(float3(3, 1, 1)) && sq.convexInside(float3(1, 1, 1)));
});

test('bezierClosest finds the nearest point of a quadratic or a cubic', () => {
	for (const c of [new bezier2(float2(0, 0), float2(50, 100), float2(100, 0)), cubics[0], cubics[2]])
		for (const t of [0.1, 0.4, 0.75]) {
			const r = bezierClosest(c.evaluate(t), c);
			assert(r.distSq < 1e-9 && c.evaluate(r.t).sub(c.evaluate(t)).len() < 1e-4);
		}
});

test('bezier flatten stays within tolerance and keeps endpoints', () => {
	const tol = 0.1;
	const dev = (pts: float2[], f: (t: number) => float2) => Math.max(...samples(f, 2000).map(p => Math.sqrt(Math.min(...pts.slice(1).map((b, i) => {
		const a = pts[i], d = b.sub(a), l = d.lensq(), t = l ? Math.max(0, Math.min(1, p.sub(a).dot(d) / l)) : 0;
		return a.add(d.scale(t)).sub(p).lensq();
	})))));
	const q = new bezier2(float2(0, 0), float2(50, 100), float2(100, 0));
	const qp = [q.c0]; bezier2Flatten(qp, q, tol);
	assert(qp.length > 3 && qp[0] === q.c0 && qp[qp.length - 1] === q.c2 && dev(qp, t => q.evaluate(t)) <= tol);
	for (const c of cubics) {
		const p = [c.c0]; bezier3Flatten(p, c, tol);
		assert(p[0] === c.c0 && p[p.length - 1] === c.c3 && dev(p, t => c.evaluate(t)) <= tol);
	}
	const closed = new bezier3(float2(0, 0), float2(100, 100), float2(-100, 100), float2(0, 0));
	const cp = [closed.c0]; bezier3Flatten(cp, closed, tol);
	assert(cp.length > 4);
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
