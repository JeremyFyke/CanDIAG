# Running Diagnostic Pipelines


Detailed documentation on CanESM pipelines is available [here](https://canesm-processor-24964b.gitlab.io/pipelines/overview.html)


## running a pipeline

The scripts under the `scripts/` sub-folder handles running a diagnostics pipelines and should be called after a model run.


## custom diagnostics

To add your own diagnostics to a pipeline:

1. Write your diagnostic code in a python function:

    ```python
    # diagnostics/mycode.py
    def myfunction(st: xr.Dataset) -> xr.Dataset:
        ...
        return transformed_st
    ```

2. Export it through `diagnostics.__init__.py`:
    ```python
    # diagnostics/__init__.py
    from .mycode import myfunction
    ```

2. Add your diagnostic to an existing pipeline (or create a new one) with the `candiag` prefix:

    ```yaml
    # mypipeline.yaml

    ...

    mystage:
      variables:
        - ST:
            dag:
              dag:
                - name: myresult
                  function: candiag.myfunction
                  args: ["ST"]
              output: myresult
    ```

 2. If you created a new pipleine, add it to the list that will be ran (defined in `run_canrpoc_pipelines.sh`)

    ```yaml
      pipelines:
        - cmip_core.yaml
        - mypipeline.yaml

    ```
