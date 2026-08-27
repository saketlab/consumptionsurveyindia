# consumptionsurveyindia

## API port change

The bundled Plumber REST API now uses port `8795` by default and binds to
`127.0.0.1`.

URL: `http://127.0.0.1:8795`

## Running the API

From an installed R package:

```r
consumptionsurveyindia::serve()
```

From this source workspace:

```r
devtools::load_all("consumptionsurveyindia")
consumptionsurveyindia::serve()
```

To use a different port or data directory:

```r
consumptionsurveyindia::serve(
  port = 9000,
  data_dir = "D:/Academics/DH307/consumptionsurveyindiadataset"
)
```

The API must be restarted after changing the port configuration.
