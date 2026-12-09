# Activate the Metashape licence for canobsR

Activates Agisoft Metashape Professional on this computer, so that
`generate_mosaics(engine = "metashape")` can use the Python module
installed by
[`canobs_install_metashape()`](https://umr-amap.github.io/canobsR/reference/canobs_install_metashape.md):

- with a licence key (node-locked licence): the key is sent to the
  activation server of Agisoft (internet access to agisoft.com needed);
  the activation is the same as in the Metashape application (*Help \>
  Activate product*) and is shared with it. The key is not stored by
  canobsR;

- with a licence server (floating licence): its address is recorded in
  the configuration of canobsR and given to Metashape (environment
  variable `agisoft_LICENSE`) each time canobsR runs it.

A Metashape 2.x licence works with every 2.x version. To free a
node-locked licence (e.g. before moving it to another computer),
deactivate it in the Metashape application.

## Usage

``` r
canobs_activate_metashape(key = NULL, server = NULL)
```

## Arguments

- key:

  character. Licence key (`XXXXX-XXXXX-XXXXX-XXXXX-XXXXX`).

- server:

  character. Instead of `key`: licence server, as `port@host` (e.g.
  `"27000@licences.my-lab.fr"`).

## Value

Invisibly, TRUE if a licence is usable.

## Examples

``` r
if (FALSE) { # \dontrun{
canobsR::canobs_activate_metashape("XXXXX-XXXXX-XXXXX-XXXXX-XXXXX")
canobsR::canobs_activate_metashape(server = "27000@licences.my-lab.fr")
} # }
```
