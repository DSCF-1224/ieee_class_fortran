# ieee_class_fortran

Additional functions for `ieee_class_type`

## Installation

The source is generated from `.fypp` files with [Fypp][fypp], in two variants, each published
on its own branch: [`default`][branch-default] (`real32` and `real64`) and
[`with_real128`][branch-with-real128] (adds `real128`). These branches contain the generated
`.f90` instead of the `.fypp` sources, so you do not need Fypp to use them.

Add `ieee_class_fortran` as a dependency in your `fpm.toml`, pointing at either branch:

```toml
[dependencies]
ieee_class_fortran = { git = "https://github.com/DSCF-1224/ieee_class_fortran", branch = "default" }
```

Pin to a specific release instead of a branch by using its tag (e.g. `tag = "v0.1.0+default"`).

[fypp]: https://github.com/aradi/fypp
[branch-default]: https://github.com/DSCF-1224/ieee_class_fortran/tree/default
[branch-with-real128]: https://github.com/DSCF-1224/ieee_class_fortran/tree/with_real128

## Available Procedures

[All procedures…](https://dscf-1224.github.io/ieee_class_fortran/lists/procedures.html)

|`function`|description|
|:---------|:----------|
|[`is_ieee_either_zero(x)`](https://dscf-1224.github.io/ieee_class_fortran/interface/is_ieee_either_zero.html)|Checks whether `x` is `ieee_negative_zero` or `ieee_positive_zero`|
|[`is_ieee_negative_inf(x)`](https://dscf-1224.github.io/ieee_class_fortran/interface/is_ieee_negative_inf.html)|Checks whether `x` is `ieee_negative_inf`|
|[`is_ieee_negative_zero(x)`](https://dscf-1224.github.io/ieee_class_fortran/interface/is_ieee_negative_zero.html)|Checks whether `x` is `ieee_negative_zero`|
|[`is_ieee_positive_inf(x)`](https://dscf-1224.github.io/ieee_class_fortran/interface/is_ieee_positive_inf.html)|Checks whether `x` is `ieee_positive_inf`|
|[`is_ieee_positive_zero(x)`](https://dscf-1224.github.io/ieee_class_fortran/interface/is_ieee_positive_zero.html)|Checks whether `x` is `ieee_positive_zero`|
|[`is_ieee_quiet_nan(x)`](https://dscf-1224.github.io/ieee_class_fortran/interface/is_ieee_quiet_nan.html)|Checks whether `x` is `ieee_quiet_nan`|
|[`is_ieee_signaling_nan(x)`](https://dscf-1224.github.io/ieee_class_fortran/interface/is_ieee_signaling_nan.html)|Checks whether `x` is `ieee_signaling_nan`|

|`subroutine`|description|
|:-----------|:----------|
|[`set_ieee_negative_inf(x)`](https://dscf-1224.github.io/ieee_class_fortran/interface/set_ieee_negative_inf.html)|Substitutes `ieee_negative_inf` to `x` using `ieee_value`|
|[`set_ieee_negative_zero(x)`](https://dscf-1224.github.io/ieee_class_fortran/interface/set_ieee_negative_zero.html)|Substitutes `ieee_negative_zero` to `x` using `ieee_value`|
|[`set_ieee_positive_inf(x)`](https://dscf-1224.github.io/ieee_class_fortran/interface/set_ieee_positive_inf.html)|Substitutes `ieee_positive_inf` to `x` using `ieee_value`|
|[`set_ieee_positive_zero(x)`](https://dscf-1224.github.io/ieee_class_fortran/interface/set_ieee_positive_zero.html)|Substitutes `ieee_positive_zero` to `x` using `ieee_value`|
|[`set_ieee_quiet_nan(x)`](https://dscf-1224.github.io/ieee_class_fortran/interface/set_ieee_quiet_nan.html)|Substitutes `ieee_quiet_nan` to `x` using `ieee_value`|
|[`set_ieee_signaling_nan(x)`](https://dscf-1224.github.io/ieee_class_fortran/interface/set_ieee_signaling_nan.html)|Substitutes `ieee_signaling_nan` to `x` using `ieee_value`|

<!-- EOF -->
