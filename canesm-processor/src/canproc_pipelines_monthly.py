from canproc.pipelines.pipelines import Pipeline
from canproc.runners import DaskRunner
import os
import sys
import time

def run_pipeline(inputs, client=None, filename: str | None = None, scheduler: str = "threads"):

    idir = inputs['input_dir']
    odir = inputs['output_dir']
    config = inputs['config']
    print("Pipeline config: ", config)
    print("Input directory: ", idir)
    print("Output directory: ", odir)

    print("creating pipelines...")
    pipeline = Pipeline(config, idir, odir)
    dag = pipeline.render()

    print("creating output directories...")
    for directory in pipeline.directories.values():
        os.makedirs(directory, exist_ok=True)

    start = time.time()
    print("running dag... (scheduler: ", scheduler, ")")
    runner = DaskRunner(scheduler=scheduler)
    if client is not None:
        runner.scheduler = client.get
        output = runner.run(dag, optimize=True)
        end = time.time()
        print(f"processing took {end - start:3.4f} seconds")
    else:

        output = runner.run(dag, optimize=True)
        end = time.time()
        print(f"processing took {end - start:3.4f} seconds")

    print("SUCCESS!")
    return True


if __name__ == "__main__":
    workers = 40
    tpc = 1

    inputs = { "config": sys.argv[1], "input_dir": sys.argv[2], "output_dir": sys.argv[3] }

    local = False
    if local:
        client = None
        cluster = None
    else:
        from dask.distributed import LocalCluster, SubprocessCluster

        cluster = LocalCluster(
            processes=True, n_workers=workers, threads_per_worker=tpc
        )  # Fully-featured local Dask cluster
        # cluster = SubprocessCluster()
        client = cluster.get_client()

    scheduler = "processes"
    if cluster:
        filename = f"client_{'processes'}_dask_c48-96_{workers}cpu_{tpc}tpc.html"
    else:
        filename = f"profile_{scheduler}_dask.html"

    run_pipeline(inputs, client, filename=filename, scheduler=scheduler)
