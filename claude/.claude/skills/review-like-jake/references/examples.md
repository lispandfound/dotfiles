# Jake's review comments: tone calibration

Real comments (lightly trimmed). Use them to match length, firmness and
phrasing, not as rules in themselves.

## One-liners
- Missing a return type
- This is just `np.isclose`.
- Move to top of module.
- You don't need to explicitly return None here.
- This should be an Enum. Definitely not a float.
- These paths are wrong.
- Double negatives make my brain hurt.
- Is this an intentional change?
- Why `None`, why not `False`?
- Why parse the topo type twice?
- You've accidentally committed in the egg-info directory
- Step 1, step 2 nonsense not required.
- Byte layout of header is helpful. everything else is noise.

## Suggestion + reason
- ```suggestion
  assert result.loc["rupture_1", 2] == pytest.approx(0.5)
  ```
  Gives better output when tests fail.
- ```suggestion
  ```
  This can be found via a git blame anyway.
- Clip here makes it clearer what is going on. (followed by a suggestion using `np.clip`)
- The nesting here makes it a bit harder to read the logic than a straight-forward if-else.

## Explaining a rule
- Returning False here is not really that desirable, you should allow the exception to bubble up to where it is actually being handled. Reason for this is that returning a boolean allows for that boolean to be (accidentally) ignored, which will result in your app not being aware it failed to generate a velocity model. Not catching the exception, on the other hand, will always at least *fail* in a way we can see.
- Are these optional arguments really optional? If `gwl = None` would cause the code to crash, then the argument shouldn't have type `Optional[float]` and should instead be `float`. The fact that providing a value to `gwl` is optional does not make the type of `gwl` optional.
- Rather than computing a path, you should accept the path as an argument. It makes it less maintainable because the path cannot be passed as an argument, and it also places implicit dependencies on the config object that make it hard for me to read at a glance.
- I think the fact that config is required in so many places in this function tells you that the function is too big. If the config's member variables were arguments to the function you would see that it is too big because you have 8 or 9 of them.
- My only concern with this test is that it is patching a lot of internals of the code it is testing, which makes it difficult to refactor that code because it will also break a lot of tests. This probably suggests that one of your functions is doing "too much". Having said that, this is your codebase and if you feel the complexity of the test is not going to impose a refactor burden then I wouldn't hold up the PR for it.
- These are probably unnecessary tests. If they need to be variable, then you should test the extraction function. If they are truly constant, you don't need to test that Python's assignment works. The test couples to implementation too tightly.
- I would remove these comments because they are likely to be immediately out of date once OQ fixes the issue. Anybody reading the code (in particular, claude) will find this comment in the future and assume the bug is still present.
- ```suggestion
  READ_COMPATIBLE_SCHEMA_VERSIONS = frozenset({SCHEMA_VERSION, "1"})
  ```
  The extra bit is archaeology that will quickly get stale and lost in future updates.

## Evidence
- This is just `np.isclose`. both `np.isclose` and `np.allclose` have been supported by numba since four years ago. (followed by a REPL session running the njit'd function)
- This is incorrect. The minimum required version can be found using vermin. If you do this, the minimum required version is actually _3.11_ not _3.8_. (followed by vermin output)
- These are *enormous* geojson payloads. On my computer, gzipping these files results in a 14x reduction in file size. (followed by `ls` output before/after)

## Performance
- Does njit provide a significant speedup here? The outer loop runs on the order of 10's of times, so the overhead from that particular loop should be rather low... how does the speed change if you just remove the njit decorator?
- Both approaches are vectorised. What makes this one faster is not vectorisation but instead the fact that `np.searchsorted` is using a binary search rather than a linear search.
- Bypassing xarray here is fine given the PR's numbers, but put them in this comment, otherwise the next reader has no reason not to put `xr.open_dataset` back.
- Creating a list here just loads all the points into memory when you only want the terrain id.

## Softening / scope
- Not a you problem, but this `load_yaml` function is completely unnecessary now.
- I know you didn't write this format specifier, but we should migrate this to a proper f-string.
- but yeah I agree, we can just keep it how it is, if we fixed the whole repo every time we would never get anything done.
- I have no idea why you'd use a pointer for that function instead of just returning an int... but regardless I don't think it is worth trying to refactor this since we're ultimately about to dump this code anyway.
- Regardless of if I agree with the changes, it shouldn't make arbitrary other changes in the PR that is quite dangerous to miss them!

## Summaries
- Only minor changes and then I am happy to see this merged.
- Just some minor type checking changes. If you fix those I'm happy for you to override the PR check and merge without another round of review.
- Massive improvement! Just a couple of infrastructure things to setup. Otherwise this is looking ready to rip on the other models.
- I've left what I think are some sensible structural changes to shrink the PR line count and make it easier to refactor in the future. Happy to chat about these changes.
- Guiding comments for refactor:
  1. Use what we know about the full scope to ensure the structure looks forward to all models. I'd rather approve a clean structure once.
  2. Use total functions rather than partial functions with panics; traits to minimise code; macros for common structure but not small functions.
  3. Benchmarking and test infra should be done right the first time.
  4. Python wraps user input; Rust has minimal validation, preferring types that refuse invalid states.
