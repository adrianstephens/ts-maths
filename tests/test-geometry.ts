import { assert, test } from './test';
import { float2, float3 } from '../dist/vector';
import { bezier2, bezier3, bezierPatch3, bezier2Flatten, bezier3Flatten, bezierClosest, polygon, reduce_spline } from '../dist/geometry';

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

test('bezierPatch3 is bilinear on an even grid, and its iso curves and tangents agree with evaluate', () => {
	const even = new bezierPatch3(Array.from({length: 16}, (_, k) => float2((k & 3) * 10, (k >> 2) * 20)));
	assert(even.evaluate(0.3, 0.7).sub(float2(9, 42)).len() < 1e-9);
	const bent = new bezierPatch3(even.control.map((c, k) => c.add(float2(Math.sin(k) * 7, Math.cos(k * 3) * 5))));
	const h = 1e-6, [u, v] = [0.4, 0.65];
	assert(bent.isoU(v).evaluate(u).sub(bent.evaluate(u, v)).len() < 1e-9 && bent.isoV(u).evaluate(v).sub(bent.evaluate(u, v)).len() < 1e-9);
	assert(bent.tangentU(u, v).sub(bent.evaluate(u + h, v).sub(bent.evaluate(u - h, v)).scale(0.5 / h)).len() < 1e-4);
	assert(bent.tangentV(u, v).sub(bent.evaluate(u, v + h).sub(bent.evaluate(u, v - h)).scale(0.5 / h)).len() < 1e-4);
	assert(bent.evaluate(1, 0).sub(bent.control[3]).len() < 1e-9 && bent.evaluate(0, 1).sub(bent.control[12]).len() < 1e-9);
});

test('beziers nest: a cubic of quadratics evaluates as a tensor product, and a cubic of cubic rows is a bezierPatch3', () => {
	const q = (k: number) => new bezier2(float3(k, 0, 1), float3(k, 5, k * k), float3(k * 2, 10, -k));
	const n = new bezier3(q(0), q(1), q(2), q(3));
	const [u, v] = [0.3, 0.8];
	const b3 = [(1 - u) ** 3, 3 * u * (1 - u) ** 2, 3 * u * u * (1 - u), u ** 3], b2 = [(1 - v) ** 2, 2 * v * (1 - v), v * v];
	const direct = [n.c0, n.c1, n.c2, n.c3].reduce((a, c, i) => a.add([c.c0, c.c1, c.c2].reduce((a, k, j) => a.add(k.scale(b3[i] * b2[j])), float3(0, 0, 0))), float3(0, 0, 0));
	assert(n.evaluate(u).evaluate(v).sub(direct).len() < 1e-9);
	const halves = n.splitAt(0.4);
	assert(halves.get(1).evaluate(0.5).evaluate(v).sub(n.evaluate(0.7).evaluate(v)).len() < 1e-9);

	const patch = new bezierPatch3(Array.from({length: 16}, (_, k) => float2((k & 3) * 10 + Math.sin(k) * 7, (k >> 2) * 20 + Math.cos(k * 3) * 5)));
	const rows = new bezier3(patch.row(0), patch.row(1), patch.row(2), patch.row(3));
	assert(rows.evaluate(v).evaluate(u).sub(patch.evaluate(u, v)).len() < 1e-9 && rows.tangent(v).evaluate(u).sub(patch.tangentV(u, v)).len() < 1e-9);
});
