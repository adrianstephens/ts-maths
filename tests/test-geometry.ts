import { assert, test } from './test';
import { float2 } from '../dist/vector';
import { bezier2, bezier3, cubic_to_quadratic, reduce_spline } from '../dist/geometry';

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
			assert(s.c.reduce((a, k, i) => a.add(k.scale(t ** i)), float2(0, 0)).sub(c.evaluate(t)).len() < 1e-9);
	}
});

test('cubic_to_quadratic stays within tol and keeps end tangents', () => {
	for (const tol of [0.1, 1, 4]) {
		for (const c of cubics) {
			const q		= cubic_to_quadratic(c, tol);
			const on	= [c.c0, ...q.slice(1).map((x, i) => x.add(q[i]).scale(0.5)), c.c3];
			assert(distance(c, q.map((x, i) => new bezier2(on[i], x, on[i + 1]))) <= tol, `within ${tol}`);
			assert(Math.abs(q[0].sub(c.c0).cross(c.c1.sub(c.c0))) < 1e-6 * c.c1.sub(c.c0).lensq(), 'start tangent');
			assert(Math.abs(q[q.length - 1].sub(c.c3).cross(c.c2.sub(c.c3))) < 1e-6 * c.c2.sub(c.c3).lensq(), 'end tangent');
		}
	}
});

test('reduce_spline returns a whole spline from c0 to c3', () => {
	for (const c of cubics) {
		const r = reduce_spline(c, 100, 1);
		assert(r.control[0] === c.c0 && r.control[r.control.length - 1] === c.c3 && Number.isInteger(r.length));
	}
});
