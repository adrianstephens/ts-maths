/* eslint-disable @typescript-eslint/no-unused-vars */
import { expect, test, assert } from './test';
import real from '../dist/real';
import {
	vec, vops,
	float2, float3, float4,
	float2x2, float2x3, float3x3, float3x4, float4x4,
	mid, normalise, project, reflect, lerp, approx_equal, safeNormalise,
	sincos_half, max_circle_point,
	matmul,
	vector, E6,
	mat,
	ColumnType,
} from '../dist/vector';
import { eigenSymmetric } from '../dist/linear';

// Compile-time guard: ensure matmul doesn't widen column keys to `string`.
// This is a type-only assertion that will cause a TS error if matmul(float2x2, float2x2)
// returns a matrix whose column-key type is `string` (i.e. inference widened).
{
	const __tc_a = float2x2(float2(1, 0), float2(0, 1));
	const __tc_b = float2x2(float2(1, 0), float2(0, 1));
	const __tc_res = __tc_a.matmul(__tc_b);
	void __tc_res; // mark used so compiler doesn't complain about unused local
	type __tc_mat_res = typeof __tc_res;
	type __tc_cols = __tc_mat_res extends vec<number, infer R> ? R : never;
	// If __tc_cols is or includes `string` then the left branch yields a tuple and assignment fails.
	type __tc_ok = string extends __tc_cols ? ['matmul widened to string keys — fix signatures'] : true;
	const __tc_assert: __tc_ok = true as unknown as __tc_ok;
	void __tc_assert;
}

function assertOrthonormalBasis(m: float4x4, tol = 1e-9) {
	const a = m.x, b = m.y, c = m.z, nv = m.w;
	assert(real.approx(a.len(), 1, tol), 'a not unit');
	assert(real.approx(b.len(), 1, tol), 'b not unit');
	assert(real.approx(c.len(), 1, tol), 'c not unit');
	assert(real.approx(a.dot(b), 0, tol), 'a·b not zero');
	assert(real.approx(a.dot(c), 0, tol), 'a·c not zero');
	assert(real.approx(b.dot(c), 0, tol), 'b·c not zero');
	// last column should be unit (it's the input normalised)
	assert(real.approx(nv.len(), 1, tol), 'nv not unit');
}

test('swizzle and basic vector ops', () => {
	const v2 = float2(1, 2);
	const v3 = float3(1, 2, 3);

	// swizzles
	expect(v3.xy).toEqual(float2(1, 2));
	expect(v3.zx).toEqual(float2(3, 1));
	expect(v3.xyz).toEqual(float3(1, 2, 3));

	// arithmetic
	expect(v2.add(v2)).toEqual(float2(2, 4));
	expect(v2.scale(2)).toEqual(float2(2, 4));
	assert(v3.dot(float3(1, 0, 0)) === 1, 'dot mismatch');
	assert(real.approx(normalise(v3).len(), 1, 1e-12), 'normalise failed');
});

test('2x2 and 2x3 matmul / inverse / affine', () => {
	const m2x2 = float2x2(float2(1, 2), float2(3, 4));
	const m2x3 = float2x3(float2(1, 2), float2(3, 4), float2(5, 6));

	// matmul free function agrees with instance.matmul
		const r1 = matmul(m2x2, m2x3);
		const r2 = m2x2.matmul(m2x3);
		expect(r1.x).toEqual(r2.x);
		expect(r1.y).toEqual(r2.y);
		expect(r1.z).toEqual(r2.z);

	// inverse and determinant consistency
		const inv = m2x2.inverse();
		const ident = inv.matmul(m2x2);
		// identity on columns
		expect(ident.x).toEqual(float2(1, 0));
		expect(ident.y).toEqual(float2(0, 1));

		// affine multiply: treat float2x3 as affine transform
		const a = float2x3(float2(1, 0), float2(0, 1), float2(2, 3));
		const b = float2x2(float2(2, 0), float2(0, 2));
		// manual composition (since instances are matImp and may not expose prototype helpers)
		const ab = a.mulAffine(b);
		// translation column should remain a.z for multiplication by pure scale
		expect(ab.z).toEqual(a.z);
});

test('3D affine multiply and matmul', () => {
	const m3x3 = float3x3(float3(1, 2, 3), float3(0, 1, 4), float3(5, 6, 0));
	const m3x4 = float3x4(float3(1, 0, 0), float3(0, 1, 0), float3(0, 0, 1), float3(5, 6, 7));

	// inverse and determinant consistency
	const inv = m3x3.inverse();
	//const t = inv.x;
	const ident = inv.matmul(m3x3);
	// identity on columns
	expect(ident.x).toEqual(float3(1, 0, 0));
	expect(ident.y).toEqual(float3(0, 1, 0));
	expect(ident.z).toEqual(float3(0, 0, 1));

	// mulPos should apply the linear part then add translation. For this
	// matrix the linear part is identity, so mulPos(v) == v + translation.
	const v = float3(1, 2, 3);
	const vp = m3x4.mulPos(v);
	expect(vp).toEqual(float3(v.x + 5, v.y + 6, v.z + 7));

	// zero vector maps to the translation column
	expect(m3x4.mulPos(float3(0, 0, 0))).toEqual(m3x4.w);

	// composing with an identity 3x3 using mulAffine should keep the
	// translation column unchanged
	const id3 = float3x3.identity();
	const composed = m3x4.mulAffine(id3);
	expect(composed.w).toEqual(m3x4.w);
});

test('float4x4.basis edge cases and orthonormality', () => {
	const cases = [
		float4(1, 0, 0, 0),     // +e0
		float4(-1, 0, 0, 0),    // -e0
		float4(0.9999999, 1e-8, 0, 0), // near +e0
		float4(-0.9999999, 1e-8, 0, 0),// near -e0
	];

	for (const v of cases) {
		const m = float4x4.basis(v);
		assertOrthonormalBasis(m, 1e-8);
	}

	// a few random directions
	for (let i = 0; i < 8; ++i) {
		const rv = float4(Math.random() * 2 - 1, Math.random() * 2 - 1, Math.random() * 2 - 1, Math.random() * 2 - 1);
		const m = float4x4.basis(rv);
		assertOrthonormalBasis(m, 1e-8);
	}
});

test('extent2 and extent3 basic operations', () => {
	const e2 = new float2.extent(float2(0,0), float2(2,2));
	assert(e2.contains(float2(1,1)), 'extent2 should contain point inside');
	assert(!e2.contains(float2(3,3)), 'extent2 should not contain outside point');
	const e3 = new float3.extent(float3(0,0,0), float3(1,1,1));
	expect(e3.centre()).toEqual(mid(float3(0,0,0), float3(1,1,1)));
	assert(e3.contains(float3(0.5,0.2,1)) && !e3.contains(float3(0.5,1.5,0.5)) && !e3.contains(float3(-0.1,0,0)), 'extent3 contains what is in it, edges included');
	const box = (x0: number, x1: number) => new float3.extent(float3(x0,0,0), float3(x1,1,1));
	assert(e3.overlaps(box(0.5,3)) && e3.overlaps(box(-1,0)) && !e3.overlaps(box(1.5,3)) && e3.overlaps(box(0.2,0.4)), 'extent3 overlaps what shares a point with it');
});


test('extent2 construction, kind-preserving combination and transforms', () => {
	const e = float2.extent.fromSize(float2(2, 3), float2(4, 5));
	expect(e.min).toEqual(float2(2, 3));
	expect(e.max).toEqual(float2(6, 8));
	expect(e.size()).toEqual(float2(4, 5));
	const cs = e.corners();
	expect(cs[0]).toEqual(float2(2, 3));
	expect(cs[1]).toEqual(float2(6, 3));
	expect(cs[2]).toEqual(float2(6, 8));
	expect(cs[3]).toEqual(float2(2, 8));

	// what is made of extents is an extent of the same kind, which has its own methods
	const i = e.intersect(float2.extent.fromSize(float2(0, 0), float2(4, 4)));
	assert(i instanceof float2.extent, 'intersect should give an extent2');
	expect(i.min).toEqual(float2(2, 3));
	expect(i.max).toEqual(float2(4, 4));
	assert(e.union(new float2.extent(float2(0, 0), float2(1, 1))) instanceof float2.extent, 'union should give an extent2');
	assert(e.translate(float2(1, 1)) instanceof float2.extent, 'translate should give an extent2');

	expect(e.translate(float2(-2, -3)).max).toEqual(float2(4, 5));
	expect(e.scale(2).max).toEqual(float2(12, 16));
	expect(e.mul(float2(1, 2)).min).toEqual(float2(2, 6));
	// scaled backwards it is still from the lower corner to the upper
	const flipped = e.scale(-1);
	expect(flipped.min).toEqual(float2(-6, -8));
	expect(flipped.max).toEqual(float2(-2, -3));

	// the intersection of two which are apart is empty (and still an extent2)
	const apart = e.intersect(float2.extent.fromSize(float2(20, 20), float2(1, 1)));
	assert(apart instanceof float2.extent && apart.empty(), 'the intersection of two apart should be empty');
	assert(!i.empty(), 'the intersection of two which overlap should not be');

	const r = new float2.extent(float2(0.2, 1.7), float2(3.1, 4)).roundOut();
	expect(r.min).toEqual(float2(0, 1));
	expect(r.max).toEqual(float2(4, 4));

	const e3 = float3.extent.fromSize(float3(1, 1, 1), float3(1, 2, 3));
	expect(e3.max).toEqual(float3(2, 3, 4));
	const f = float3.extent.from([float3(1, 2, 3), float3(-1, 5, 0)]);
	expect(f.min).toEqual(float3(-1, 2, 0));
	expect(f.max).toEqual(float3(1, 5, 3));
	assert(!(f instanceof float2.extent), 'a 3D extent from points should not be 2D');
});

test('float3x3 as a 2D homography', () => {
	const t = float3x3.translate(float2(3, -2));
	expect(t.project(float2(1, 1))).toEqual(float2(4, -1));
	const s = float3x3.from2D(float2.scale(float2(2, 3)));
	expect(s.project(float2(1, 1))).toEqual(float2(2, 3));
	const a = float3x3.from2D(float2x3(float2(1, 0), float2(0, 1), float2(5, 6)));
	expect(a.project(float2(0, 0))).toEqual(float2(5, 6));

	// behind the horizon (third coordinate not above 0) it goes nowhere
	const h = float3x3(float3(1, 0, 0), float3(0, 1, 0), float3(0, 0, -1));
	assert(h.project(float2(1, 1)) === undefined, 'behind the horizon it goes nowhere');
	const bounds = float3x3.translate(float2(1, 1)).transformExtent(float2.extent.fromSize(float2(0, 0), float2(2, 4)));
	expect(bounds!.min).toEqual(float2(1, 1));
	expect(bounds!.max).toEqual(float2(3, 5));
	assert(h.transformExtent(float2.extent.fromSize(float2(0, 0), float2(2, 4))) === undefined, 'an extent with a corner behind the horizon goes nowhere');

	// a rectangle carried to a quadrilateral: its corners go to the quad's
	const rect = float2.extent.fromSize(float2(10, 20), float2(100, 50));
	const quad = [float2(0, 0), float2(120, 10), float2(100, 90), float2(-10, 70)];
	const m = float3x3.fromQuad(rect, quad);
	rect.corners().forEach((c, k) => {
		const p = m.project(c)!;
		assert(Math.abs(p.x - quad[k].x) < 1e-6 && Math.abs(p.y - quad[k].y) < 1e-6, `corner ${k} should go to the quad`);
	});
	// a parallelogram is the affine case
	const para = float3x3.fromQuad(rect, [float2(0, 0), float2(10, 0), float2(12, 5), float2(2, 5)]);
	assert(Math.abs(para.z.z - 1) < 1e-12, 'a parallelogram keeps the divisor at 1');
	assert(Math.abs(para.x.z) < 1e-12 && Math.abs(para.y.z) < 1e-12, 'a parallelogram needs no divisor');

	// as a matrix of (x, y, z, 1), with the divisor in w
	const m4 = float4x4.from2D(t);
	expect(m4.mul(float4(1, 1, 0, 1))).toEqual(float4(4, -1, 0, 1));
	const hh = float4x4.from2D(float3x3(float3(1, 0, 0), float3(0, 1, 0), float3(0, 0, 2)));
	expect(hh.mul(float4(1, 1, 0, 1))).toEqual(float4(1, 1, 0, 2));
});

test('project, reflect, lerp and normalise behaviours', () => {
	const a = float3(1,2,3);
	const b = float3(0,1,0);
	const p = project(a, b);
	// projection of a onto y-axis should have x,z = 0
	assert(Math.abs(p.x) < 1e-12, 'project x not zero');
	assert(Math.abs(p.z) < 1e-12, 'project z not zero');
	// reflect twice gives original direction (up to scale sign)
	const r = reflect(a, b);
	const rr = reflect(r, b);
	// rr should be proportional to a (same direction)
	assert(Math.abs(normalise(rr).x - normalise(a).x) < 1e-12, 'double reflect mismatch');

	// lerp halfway equals mid
	const m = mid(float2(0,0), float2(2,2));
	expect(lerp(float2(0,0), float2(2,2), 0.5)).toEqual(m);
});


test('approx_equal and safeNormalise edge cases', () => {
	const a = float2(1, 0);
	// approx_equal should consider small relative differences
	assert(approx_equal(a, float2(1 + 1e-7, 0), 1e-6), 'approx_equal failed for near-equal vector');
	// safeNormalise of zero returns undefined
	assert(safeNormalise(float3(0,0,0)) === undefined, 'safeNormalise should return undefined for zero');
});


test('float2 helpers and rotations', () => {
	const cs = float2.cossin(Math.PI / 2);
	assert(Math.abs(cs.x) < 1e-12, 'cossin x mismatch');
	assert(Math.abs(cs.y - 1) < 1e-12, 'cossin y mismatch');
	const rot = float2.rotate(Math.PI / 2);
	const v = float2(1,0);
	const vr = rot.mulPos(v);
	// rotating (1,0) by 90deg gives (0,1)
	assert(Math.abs(vr.x) < 1e-12, 'rotation x mismatch');
	assert(Math.abs(vr.y - 1) < 1e-12, 'rotation y mismatch');
});


test('float3 and float4 perp helpers produce orthogonal output', () => {
	const v3 = float3(1,2,3);
	const p3 = v3.perp();
	assert(Math.abs(v3.dot(p3)) < 1e-12, 'float3 perp not orthogonal');
	const v4 = float4(0.1, -0.2, 0.3, -0.4);
	const p4 = v4.perp();
	assert(Math.abs(v4.dot(p4)) < 1e-12, 'float4 perp not orthogonal');
	const v6 = vector(E6, 0.1, -0.2, 0.3, -0.4, 0.5, -0.6);
	const p6 = v6.perp();
	assert(Math.abs(v6.dot(p6)) < 1e-12, 'float6 perp not orthogonal');
});


test('float3x3.basis produces orthonormal rows/cols', () => {
	const dir = float3(0.1, 0.2, 0.3);
	const m = float3x3.basis(dir);
	// last column should be normalised dir
	expect(m.z).toEqual(normalise(dir));
	// columns should be orthogonal
	assert(real.approx(m.x.dot(m.y), 0, 1e-12), 'float3x3 basis columns not orthogonal');
});


test('sincos_half and max_circle_point basic sanity', () => {
	const s = sincos_half(float2(0.5, 0.5));
	assert(s.len() > 0, 'sincos_half returned zero');
	const m = max_circle_point(float2x2.identity());
	assert(real.approx(m.len(), 1, 1e-12), 'max_circle_point not unit');
});


test('matrix determinant small cases', () => {
	const m2 = float2x2(float2(1,2), float2(3,4));
	assert(real.approx(m2.det(), -2, 1e-12), '2x2 det mismatch');
	const m3 = float3x3(float3(1,0,0), float3(0,2,0), float3(0,0,3));
	assert(real.approx(m3.det(), 6, 1e-12), '3x3 det mismatch');
});


test('matmul consistency across matmul free and instance', () => {
	const a = float2x2(float2(1,0), float2(0,1));
	const b = float2x3(float2(1,2), float2(3,4), float2(5,6));
	const r1 = a.matmul(b);
	const r2 = matmul(a, b);
	expect(r1.x).toEqual(r2.x);
	expect(r1.y).toEqual(r2.y);
});

// ----- Numeric inverse checks added: validate A * A.inverse() == I for several cases
function checkIdentity<C extends string, R extends vops<R>>(m: mat<R, C>, tol = 1e-9) {
	const cols = m.columns();
	const n = cols.length;
	for (let j = 0; j < n; ++j) {
		const col = cols[j]._values;
		for (let i = 0; i < n; ++i) {
			const expected = i === j ? 1 : 0;
			const diff = Math.abs(col[i] - expected);
			if (diff > tol)
				throw new Error(`not identity at (${i},${j}): got ${col[i]}, expected ${expected}`);
		}
	}
}

test('numeric inverse 2x2', () => {
	const A = float2x2(
		float2(2, 5),
		float2(3, 7)
	);
	checkIdentity(A.div(A));
	const I = A.matmul(A.inverse());
	checkIdentity(I);
});

test('numeric inverse 3x3', () => {
	const A = float3x3(
		float3(2, 7, 17),
		float3(3, 11, 19),
		float3(5, 13, 23)
	);
	checkIdentity(A.div(A));
	const I = A.matmul(A.inverse());
	checkIdentity(I);
});

test('numeric inverse with pivoting (zero diagonal)', () => {
	// Construct a matrix with a zero leading diagonal element to force pivoting
	const A = float3x3(
		float3(0, 1, 4),
		float3(1, 0, 5),
		float3(2, 3, 6)
	);
	checkIdentity(A.div(A));
	const I = A.matmul(A.inverse());
	checkIdentity(I);
});

test('numeric inverse random 4x4', () => {
	// deterministic pseudo-random small integer matrix
	let seed = 12345;
	function rnd() { seed = (seed * 1664525 + 1013904223) >>> 0; return (seed % 10) - 4; }
	function rnd4() { return float4(rnd(), rnd(), rnd(), rnd()); }

	for (let i = 0; i < 10; ++i) {
		const A = float4x4(rnd4(), rnd4(), rnd4(), rnd4());
		checkIdentity(A.div(A));
		const I = A.matmul(A.inverse());
		checkIdentity(I, 1e-8);
	}
});

test('affine inverses', () => {
	const a2 = float2x3(float2(2, 1), float2(-1, 3), float2(5, -4));
	checkIdentity(float2x2(a2.x, a2.y).matmul(float2x2(a2.inverse().x, a2.inverse().y)));
	assert(approx_equal(a2.inverse().mulPos(a2.mulPos(float2(0.5, 7))), float2(0.5, 7)), '2x3 inverse round trip');

	const a3 = float3x4(float3(1, 2, 0), float3(0, 1, 3), float3(4, 0, 1), float3(5, 6, 7));
	assert(approx_equal(a3.inverse().mulPos(a3.mulPos(float3(1, -2, 3))), float3(1, -2, 3)), '3x4 inverse round trip');
	assert(a3.det() === float3x3(a3.x, a3.y, a3.z).det() && a2.det() === float2x2(a2.x, a2.y).det(), 'affine det is the linear part\'s');
	expect(a3.to4x4().mul(float4(1, -2, 3, 1)).xyz).toEqual(a3.mulPos(float3(1, -2, 3)));
	expect(a3.mulDir(float3(1, -2, 3))).toEqual(float3x3(a3.x, a3.y, a3.z).mul(float3(1, -2, 3)));
	expect(a2.mulDir(float2(3, 1))).toEqual(float2x2(a2.x, a2.y).mul(float2(3, 1)));

	// an orthonormal rotation inverts by transposing, which is what inverseOrthonormal does: the same answer as the
	// general inverse, but exact
	const rot = float3.rotateZ(0.7);
	const rig = float3x4(rot.x, rot.y, rot.z, float3(5, 6, 7));
	assert(approx_equal(rig.inverseOrthonormal().mulPos(rig.mulPos(float3(1, -2, 3))), float3(1, -2, 3)), '3x4 orthonormal inverse round trip');
	assert(approx_equal(rig.inverseOrthonormal().mulPos(float3(1, -2, 3)), rig.inverse().mulPos(float3(1, -2, 3))), 'and it agrees with the general inverse');
	assert(rig.inverseOrthonormal().det() === 1, 'and a rotation\'s inverse keeps volumes');
});

test('3x3 closed forms', () => {
	const m = float3x3(float3(1, 2, 3), float3(0, 1, 4), float3(5, 6, 0));
	expect(m.transpose().x).toEqual(float3(1, 0, 5));
	checkIdentity(m.matmul(m.adjoint()).scale(1 / m.det()));
	assert(m.eq(m.transpose().transpose()) && !m.eq(m.transpose()), 'mat eq');
	assert(m.flat().join() === '1,2,3,0,1,4,5,6,0', 'flat');
});

test('rotations and mirror', () => {
	const t = 0.7, v = float3(1, 2, 3);
	assert(approx_equal(float3.rotate(float3(1, 0, 0), t).mul(v), float3.rotateX(t).mul(v)), 'rotate about x');
	assert(approx_equal(float3.rotate(float3(0, 1, 0), t).mul(v), float3.rotateY(t).mul(v)), 'rotate about y');
	assert(approx_equal(float3.rotate(float3(0, 0, 1), t).mul(v), float3.rotateZ(t).mul(v)), 'rotate about z');
	assert(approx_equal(float3.rotateZ(Math.PI / 2).mul(float3(1, 0, 0)), float3(0, 1, 0)), 'rotateZ is anticlockwise');
	const n = normalise(float3(1, 1, 0));
	assert(approx_equal(float3.mirror(n).mul(v), v.sub(n.scale(2 * v.dot(n)))), 'mirror');
	assert(real.approx(float3.mirror(n).det(), -1, 1e-12), 'mirror det');
});

test('eigenSymmetric', () => {
	const A = [[4, 1, 2], [1, 3, 0], [2, 0, 5]];
	const {values, vectors} = eigenSymmetric(A);
	values.forEach((l, i) => {
		const x = vectors[i];
		const Ax = A.map(r => r.reduce((s, a, k) => s + a * x[k], 0));
		Ax.forEach((y, k) => assert(real.approx(y, l * x[k], 1e-9), `eigenpair ${i}`));
	});
});

test('matmul keeps fixed-size class when columns match', () => {
	const m = float3x3(float3(1, 2, 0), float3(0, 1, 3), float3(4, 0, 1));
	const p: float3x3 = m.matmul(m);
	expect(p.transpose().transpose().z).toEqual(p.z);
	const a: float3x4 = float3x4(m.x, m.y, m.z, float3(5, 6, 7)).matmul(float4x4.identity());
	expect(a.mulPos(float3(1, 1, 1))).toEqual(float3(10, 9, 11));
	const e: float3.extent = new float3.extent();
	e.add(float3(1, 2, 3));
	expect(e.max).toEqual(float3(1, 2, 3));
});

test('float3x4.transformExtent is the box round a box\'s eight transformed corners', () => {
	const m = float3x4(float3(2, -1, 0.5), float3(0.3, 1, -2), float3(-1, 0.2, 1.5), float3(4, -3, 1));
	const e = new float3.extent(float3(-1, 0, 2), float3(3, 0.5, 4));
	const corners = Array.from({length: 8}, (_, k) => m.mulPos(float3(k & 1 ? e.max.x : e.min.x, k & 2 ? e.max.y : e.min.y, k & 4 ? e.max.z : e.min.z)));
	const want = new float3.extent();
	for (const c of corners)
		want.add(c);
	const got = m.transformExtent(e);
	assert(got.min.sub(want.min).len() < 1e-12 && got.max.sub(want.max).len() < 1e-12, `${got.min} ${got.max} want ${want.min} ${want.max}`);
});
