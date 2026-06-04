import argparse
from canproc import register_module
from canproc.pipelines import Pipeline
#from canproc.runners import DaskRunner, DaskDistributedRunner
from canproc.runners.ray import RayRunner
import diagnostics
import os

def run_pipeline(config: str, input: str, output: str, scheduler: str, workers: int, threads_per_worker: int):

    # we could register multiple modules here in addition to diagnostics
    # depending how we want the code organized. e.g., ocean, atmosphere, etc
    register_module(diagnostics, prefix='candiag')

    pipeline = Pipeline(config, input, output)
    dag = pipeline.render()

    for directory in pipeline.directories.values():
        os.makedirs(directory, exist_ok=True)

    #if scheduler == "distributed":
    #    runner = DaskDistributedRunner(workers=workers, threads_per_worker=threads_per_worker)
    #else:
    #    runner = DaskRunner(scheduler=scheduler)
    runner = RayRunner(
        num_cpus=workers,
        runtime_env={"py_modules": [diagnostics]},
    )

    runner.run(dag)


if __name__ == '__main__':

    parser = argparse.ArgumentParser(
        description="Run a CanESM pipeline after registering the diagnostics packages"
    )
    parser.add_argument("-c", "--config", required=True, type=str)
    parser.add_argument("-i", "--input", required=True, type=str)
    parser.add_argument("-o", "--output", required=True, type=str)
    parser.add_argument("-s", "--scheduler", default="threads", type=str)
    parser.add_argument("-w", "--workers", default=1, type=int)
    parser.add_argument("-t", "--threads_per_worker", default=1, type=int)

    args = parser.parse_args()

    run_pipeline(
        args.config,
        args.input,
        args.output,
        args.scheduler,
        args.workers,
        args.threads_per_worker
        )
