This file belongs to project with code [3-letter code], formally titled: [e.g., the philosophy of conscious contemplation and contemplative consciousness].

The project is headed and maintained by [initials], please contact at [Uni email; permanent email].

## Questions & Aims

[main aims or research questions]

## Metadata

Work started: yyyy-mm
Work finished: yyyy-mm

published: [y/n]
citation (APA): [citation/NA]

## Cite this data <!--bibtex -->

```
@{
    ...
}
```

## project info

n_participants:

methods: [e.g., EEG - visual perception task]

analysis: [e.g., linear mixed models]

data type(s): [e.g., EEG, behavioural, demographics, skin conductance, fMRI]

## comments

[deviations from template]
[lessons from project execution]

## Install

To install the conda environment, use

```
conda env create -f environment.yml
```

To install the R environment, open the .Rproj file, which will install the [renv package](https://rstudio.github.io/renv/articles/renv.html), then run:
```
renv::restore()
```

### Using whisperx (only needed with audios)

If you want to transcribe audios automatically by using whisperx (the current project runs commit `b6665230`), you'll have to install it manually after the command above by running the following

```
pip install git+https://github.com/m-bain/whisperx.git@b6665230042406c7c76d91b8a7c46dc88c2a2bd0
```

Finally, if you're using CUDA with whisperx, you might have to override the installs whisperx has made (rerun the conda script suggested in the [pytorch website](https://pytorch.org/get-started/locally/)). For me, that was:

```
conda install pytorch torchvision torchaudio pytorch-cuda=11.8 -c pytorch -c nvidia
```
