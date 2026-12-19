# Jake's academic background

Source: UC internal transcript (fetched 2026-10-14) + courseinfo.canterbury.ac.nz pages for each occurrence. GPA 8.74/9; essentially every course A+.

**Degrees**
- BSc 2020, double major Computer Science + Mathematics.
- MSc with Distinction 2021–22, Mathematics. Thesis (MATH690): "Unitals in Projective Planes Revisited" — finite geometry / combinatorics.
- PhD from 2026-01, Earthquake Engineering (ENEQ790) — the rupture_generator work. Supervisory agreement approved 2026-08-19.

**Mathematics taken**
- 100: MATH102/103 (single-var calculus, intro linear algebra, eigen, Taylor series, elementary ODEs, intro probability), MATH120 (logic, number theory, sets, relations, graph theory).
- 200: MATH201 multivariable/vector calculus (Jacobians, Lagrange multipliers, Green/Stokes/divergence); MATH202 ODEs (systems, phase plane, intro numerics, stiffness, Laplace, Fourier series, intro Fourier transforms); MATH203 linear algebra (vector spaces, spectral theorem, Gram–Schmidt/QR, LU, norms, condition numbers, least squares); MATH220 crypto (RSA, ElGamal, finite fields, LFSRs) + graph theory (matchings, flows, chromatic polys); MATH240 real analysis (sequences, continuity, series) + group theory.
- 300: MATH303 applied matrix algebra (Householder/Givens QR, SVD, Cholesky, eigenvalue algorithms, LP/IP); MATH320 combinatorics (optimisation, enumeration, set systems); MATH321 rings & fields (ideals, polynomial rings, field extensions, finite fields, constructibility); MATH324 cryptography & coding theory; MATH343 metric, normed & Hilbert spaces (completeness, compactness, infinite-dim spaces).
- 400: MATH401 dynamical systems (interval maps, chaos, symbolic dynamics, Hartman–Grobman, invariant/centre manifolds, bifurcations); MATH411 Galois theory; MATH414 computational methods (numerical PDEs intro, eigenvalue numerics, FFT, approximation; stability/convergence); MATH426 projective geometry (cross-ratio, collineations, conics, non-Desarguesian planes); MATH428 topology (point-set, quotients, manifolds, fundamental group); MATH429 matroid theory (Tutte polynomial, excluded minors); MATH440 advanced graph theory.

**Computer science taken**
- COSC121/122 Python, data structures, big-O. ENCE260 C, architecture, embedded. COSC261 automata, Chomsky hierarchy, computability, compilers/parsers. COSC262 algorithms (D&C, DP, greedy, graphs, max-flow, red-black trees, computational geometry: convex hulls, plane sweep, kD/quadtrees, triangulation). COSC264 networking. COSC363 graphics (OpenGL, transforms, lighting, shaders). COSC367 AI (search, logic/Prolog, Bayes nets, CSPs, simulated annealing, GAs). COSC401 ML (learning theory, SVMs/kernels, graphical models, RL, ensembles). COSC440 deep learning (backprop, CNN/RNN, generative, attention). COSC471 NLP (EM, word2vec, language models, Viterbi).
- Also ECON104/105 (intro micro/macro), SCIE101.

**Self-taught since 2026 (from ~/notes/, denote org files, read 2026-10-14)**
- Monte Carlo / variance reduction — strong, derives own results. Importance sampling (optimal density, degeneracy, defensive mixtures, multi-fidelity IS, cross-entropy tilting `p0·(p*)^β`), stratified sampling with Lagrange-optimal allocation `p_i ∝ √(λ_rup,i λ_i)`, multinomial vs fixed counting with covariances via Wald's identity and law of total covariance, control variates, MLMC, subset simulation, KL decomposition of weighted mixtures. Read Rubinstein & Kroese *Simulation and the Monte Carlo Method* ch. 5 and Liu *MC Strategies*. So probability is practically fluent despite no STAT courses.
- PSHA and ground-motion models — working knowledge: hazard curves, NSHM2022 logic tree and GMM weights, lognormal GMMs, between/within-event residual partitioning, epistemic vs aleatory, CyberShake sampling strategies.
- Elasticity — studied Shearer *Introduction to Seismology* ch. 2 rigorously (stress-tensor symmetry via the divergence theorem, Hooke's law as the Hessian of strain energy, the 21 independent c_ijkl). Elastic wave propagation and representation theorems don't appear in the notes.
- Anelastic attenuation — good conceptual grasp: Q, memory variables and the ODE for exponential relaxation, number of mechanisms vs frequency band, SW4 vs EMOD3D coarse-grained Q.
- Numerical wave simulation and HPC — hands-on practitioner: SW4 tuning (MPI/OpenMP, compile flags, float vs double, mesh refinement, CFL 1.3 trials), FD stencils for the 1D wave equation, validation ladders, BVH vs voxel spatial indexing for tetrahedral basin meshes. The DRM / nonlinear soil note says outright "do not really have the background".
- Kinematic rupture generation — read the Graves–Pitarka papers (2010, 2016, 2019 refinements). Rupture physics depth (dynamic rupture, friction laws) isn't in the notes.

**From grepping Claude Code transcripts (user messages only, 2026-10-14)**
- Only 4 rupture_generator sessions survive (older ones cleaned up), so this source under-represents rupture work. The rupture_generator project memory has topic notes on this work.
- Heavy volume on workflow and software (Rust/numba/jax ~120 hits, MPI/GPU ~65, meshes ~70), IMs/pSA/filters (~75–120), SW4 attenuation slides and CFL experiments. Uses moment = μ·slip·area, NORTA for truncated normals, circulant embedding and Nyquist/aliasing correctly and unprompted.
- Few "explain this" questions. Ones seen: what a paper's "variance decomposition thing" is, and how the HF method treats stress drop. Questions tend to be about design and code, not definitions.

**How to talk to them**
- Skip definitions: proof, algebra, combinatorics, geometry/topology, numerical linear algebra, Hilbert spaces, dynamical systems, algorithms, ML. Same for Monte Carlo and estimator variance, PSHA/GMMs, and FD/HPC practice.
- Brief first-principles framing (anchored in linear algebra/analysis analogies) for continuum and wave physics beyond static elasticity, rupture dynamics and source spectra (Brune, corner frequency, stress drop), nonlinear site response, measure-theoretic probability, and complex analysis. Random-field and spectral-density theory is in between: they use it fluently in code, but it was learned on the job.
