package currexx.backtest

enum DataProvider(
    val name: String,
    val directory: String,
    val july2023: String,
    val july2024: String,
    val july2025: String,
    val july2026: Option[String]
):
  case Dukascopy extends DataProvider(
        name = "Dukascopy",
        directory = "dukascopy-historic-data",
        july2023 = "1year-2023-07-2024-06",
        july2024 = "1year",
        july2025 = "1year-2025-07-2026-06",
        july2026 = None
      )

  case Oanda extends DataProvider(
        name = "Oanda",
        directory = "oanda-historic-data",
        july2023 = "2023-07-2024-06",
        july2024 = "2024-07-2025-06",
        july2025 = "2025-07-2026-06",
        july2026 = Some("2026-07-2026-11")
      )

  def filePath(pair: String, suffix: String): String = s"$directory/$pair-1h-$suffix.csv"
