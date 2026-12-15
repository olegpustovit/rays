# Offline final renders

An offline final render cooks the selected camera and scene through the requested timeline state once. The existing editor preview and ordinary render defaults retain their current settings. The offline render keeps the cooked scene resident and owns its film, sampling, and output lifetime.

## Sketch settings

Use a typed final-render preset on the existing settings graph. The selected preset supplies output dimensions, sampling limits, resource budgets, firefly controls, outputs and view transform. Output resolution and camera default to the scene when the preset omits them. Add each field when its engine stage lands. The graph card and inspector use the same schema and normal property edits so a UI change round-trips through Lisp. An explicit CLI override applies only to the current job. Secrets and machine paths stay out of presets.

## Resolution and resource scheduling

Use integer windows of one full film. Pixel centers, camera jitter, lens samples, seed, shutter, and vignette all use full-film coordinates. A window has local, bounded GPU indices and shares the cooked scene and acceleration structures with the other windows. Assemble completed windows in a disk-backed film and write full-width scanlines. Apply full-film effects after assembly. Require bit-exact linear crop results against an untiled render on each backend, including depth of field.

Size each submission from observed device time, with substantial headroom below Windows' two-second limit. Start with a conservative bounded sample and pixel count, reduce the work after an expensive dispatch, and raise it slowly after sustained headroom. Keep the controls native so headless jobs do not depend on environment variables. Reserve memory for the scene, acceleration build, film and output. Shrink the film window when the GPU budget is tight. Pause and checkpoint before proceeding if host memory falls below admission. Return an explicit resource error when a fixed scene allocation cannot fit. Never discard work to satisfy a budget. A scheduler regression uses a simulated slow GPU to check every submitted work estimate against the configured budget.

The first resolution stage uses the existing Lisp scene width and height. The headless scene render automatically starts buckets above the single-film limit. The \`--tile-size WIDTHxHEIGHT\` override also allows exercising buckets at small sizes. Each bucket writes resolved rows into the staging film. The standalone \`material/film\` bloom and grain effects require whole-film processing and are reported as unavailable for bucket output until the full-film grader lands.

The scheduling stage uses one sample per pixel at a time and measures aligned groups of film pixels. Trace and resolve learn separate group sizes. The renderer resolves once per completed bucket. The settings graph exposes \`offline_gpu_ms\`, \`offline_host_mib\` and \`offline_vram_mib\` as optional job budgets. Zero selects automatic values. An explicitly set budget enables the offline scheduler on small films, and bucket renders always use it. Device admission reserves space after the resident scene is installed. Host admission waits for memory at cook and sample boundaries. If pressure persists, the job reports the requested and observed byte counts.

## Sampling and recovery

Track sample count and luminance variance with a stable online estimator. A fixed mode retains absolute per-pixel sample indices so bucket order and resume preserve results. An adaptive mode assesses the standard error after a minimum sample count. Report both linear luminance standard error and relative error after the active view transform. Use a display-space floor in the relative denominator so near-black folds get a stable threshold. Stop at the enabled sample, noise, or time limit and record which condition fired. Persist scene and render identities, tile bounds, sample indices, estimator state, and completed film data with an atomic commit. Resume validates those identities before accepting any data.

The sampling stage exposes \`offline_noise_percent\`, \`offline_min_spp\`, \`offline_time_seconds\` and \`offline_checkpoint_spp\` on the settings graph. It tracks RGB and luminance second moments with actual sample counts and propagates the standard error around the current mean through the active display transform. The noise stop uses the 95th percentile of relative display error across spatially stratified probes, with a display-luminance floor for dark pixels. Uniform allocation is the default. Set `:offline_allocation "pixel"` with an error threshold to opt into per-pixel allocation. Stopping from the beauty samples can bias their mean until allocation uses separate pilot samples. After the minimum, two successive checks must pass before a pixel freezes. Its accumulated color, variance, and terminal sample index stay resident and are included in each checkpoint. Frozen pixels bypass subsequent path traversal, and alpha and noise resolve against their individual sample counts. Use uniform allocation as the reference for a matched-error benchmark. The sampling-time allowance is shared across buckets by area, and every bucket receives at least one sample. Completed and in-progress checkpoints identify their stop condition and elapsed sampling time. Keep the two newest atomic commits for recovery and discard them only after the full image is published.

Firefly control is opt-in. Expose a scene-linear sample luminance limit and an indirect-only mode. Scale RGB together and document the energy bias. Keep camera-visible emission separate. Measure those controls independently from light selection and glossy path regularization. A shared probability model for light selection, next-event estimation, and BSDF-hit MIS must agree in both directions. Compare White Gold tele at 1440p by time to equal independent-half error and compare the old and new firefly counts on all eight heroes.

The transport stage exposes `offline_sample_clamp` for reflected sample luminance and `offline_indirect_clamp` for radiance after multiple interactions. A positive value limits linear luminance before the sample enters the film and scales all three channels equally. Camera-visible environment, emission and directly viewed emitters bypass the limit. The limit removes some expected energy, so use the same scene exposure when comparing results, and compare the linear beauty as well as the graded image. Zero keeps the existing estimator for that control.

`offline_ray_origins` can select `scale-aware` offsets for shadow and continuation rays. The origin moves in float32 ULPs along the geometric normal, with a small additive fallback near zero, following [Wächter and Binder](https://research.nvidia.com/publication/2019-03_fast-and-robust-method-avoiding-self-intersection). Analytic spheres reconstruct the surface from their center and radius, and an exterior ray starts beyond the source's far root if rounding puts it ahead of the origin. Both rectangle-light sampling and its shadow ray use the shifted point, as does the matching BSDF-hit PDF. Preview keeps the legacy origin policy.

`offline_secondary_roughness` sets a GGX roughness floor after a diffuse or volume-scattering interaction. It leaves primary glints unchanged and alters secondary transport. `offline_light_sampling` can select power-weighted rectangle lights using emitted luminance, area and sidedness, mixed with a uniform fraction to keep dim sources eligible. Both next-event estimation and BSDF-hit MIS use the probability from the same CDF. In this mode, the BSDF mixture also spends a greater fraction of draws on the smooth lobe when rectangle lights are present. Its evaluation and sampling PDFs use that same mixture. Environment and sun sampling retain their own distributions.

## Files and entry point

Write linear OpenEXR beauty and selected albedo, normal, depth and alpha channels. Support half and float storage. Add per-light layers after the core channels are verified. Preserve scene-linear data alongside the graded image. The built-in display path applies exposure, a filmic shoulder, saturation, bloom and clarity, with bloom and clarity specified as fractions of film width. Publish final files atomically and retain recoverable film data if publication fails. Prefer existing codecs and a small standards-based writer within the existing dependency rules.

Expose headless final rendering through rays render --final with sketch settings, camera selection, progress, ETA, and explicit completion. The acceptance run produces all eight Show2 8K stills at the 4096-spp quality target, with no external render or post-processing scripts.

## Merge order

1. Full-film projection and built-in bucket rendering, with an exact crop regression.
2. Measured GPU scheduling and host and device memory admission.
3. Fixed and adaptive sampling, progress and restart-safe checkpointing.
4. Sample limits, light sampling and glossy-path controls.
5. Native linear and display outputs, AOVs and full-film grading.
6. Final entry point and Show2 acceptance.

Each stage branches from current origin/dev after the preceding interface lands and hands its SHA to the Metal merge lane. Every stage includes a focused regression under the existing caps. Compare native results with the approved 1440p stills before promoting the first 8K run.
