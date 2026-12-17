# HPC AccessMod Urban Green Areas Workflow README

## Overview

This workflow allows analysing the access to Urban Green Areas in 12k cities around the world. It separates input preparation from the main AccessMod computation and supports job arrays for parallel execution.

---

## Pulling the Apptainer Images

In the HPC environment, first pull the required Apptainer images:

```bash
apptainer pull images/accessmod.sif docker://fredmoser/accessmod:5.9.0
apptainer pull images/accessmodinputs.sif docker://ptimoner/accessmodinputs:0.2
```

These images contain all necessary dependencies for AccessMod and input preparation.

---

## Running the Workflow

To start the workflow, navigate to the `/UGA` directory and run:

```bash
bash run.sh output_dir task_file
```

* `output_dir` : Directory where results will be saved.
* `task_file`  : File containing the list of tasks (cities) to process.

### What happens:

1. The script reads `task_file` and divides the cities into jobs for array submission.
2. Each job prepares the inputs and temporary directories for AccessMod.
3. The main AccessMod R script is launched for each job, with all necessary files bind-mounted.
   

<img width="983" height="509" alt="workflow-2" src="https://github.com/user-attachments/assets/beb4ef6b-1a96-4bef-9d77-f18c32032fcd" />

