"""Time-since-vaccination categorisation."""
from __future__ import annotations

from typing import Dict

import numpy as np
import pandas as pd

DOSE_COLUMNS = [
    "FirstDose",
    "SecondDose",
    "DoseAdditional1",
    "DoseAdditional2",
    "DoseAdditional3",
]


def _lag(array: np.ndarray, lag: int) -> np.ndarray:
    if lag <= 0:
        return array.copy()
    result = np.zeros_like(array)
    if lag < len(array):
        result[lag:] = array[:-lag]
    return result


def _categorise_group(group: pd.DataFrame) -> pd.DataFrame:
    arr_fd = group["FirstDose"].fillna(0).to_numpy()
    arr_sd = group["SecondDose"].fillna(0).to_numpy()
    arr_ad1 = group["DoseAdditional1"].fillna(0).to_numpy()
    arr_ad2 = group["DoseAdditional2"].fillna(0).to_numpy()
    arr_ad3 = group["DoseAdditional3"].fillna(0).to_numpy()

    total_ad3 = np.cumsum(arr_ad3)
    total_ad2 = np.maximum(np.cumsum(arr_ad2), total_ad3)
    total_ad1 = np.maximum.reduce(
        [np.cumsum(arr_ad1), np.cumsum(arr_ad2), np.cumsum(arr_ad3)]
    )
    total_sd = np.maximum.reduce(
        [np.cumsum(arr_sd), np.cumsum(arr_ad1), np.cumsum(arr_ad2), np.cumsum(arr_ad3)]
    )

    exposures: Dict[str, np.ndarray] = {}

    for i in range(1, 209):
        exposures[f"ad3_{i}"] = _lag(arr_ad3, i - 1)

    remaining_ad3 = total_ad3.copy()
    for i in range(1, 209):
        ad2 = _lag(arr_ad2, i - 1)
        exposures[f"ad2_{i}"] = np.maximum(ad2 - remaining_ad3, 0)
        remaining_ad3 = np.maximum(remaining_ad3 - ad2, 0)

    remaining_ad2 = total_ad2.copy()
    for i in range(1, 209):
        ad1 = _lag(arr_ad1, i - 1)
        exposures[f"ad1_{i}"] = np.maximum(ad1 - remaining_ad2, 0)
        remaining_ad2 = np.maximum(remaining_ad2 - ad1, 0)

    remaining_ad1 = total_ad1.copy()
    for i in range(1, 209):
        sd = _lag(arr_sd, i - 1)
        exposures[f"sd_{i}"] = np.maximum(sd - remaining_ad1, 0)
        remaining_ad1 = np.maximum(remaining_ad1 - sd, 0)

    remaining_sd = total_sd.copy()
    for i in range(1, 209):
        fd = _lag(arr_fd, i - 1)
        exposures[f"fd_{i}"] = np.maximum(fd - remaining_sd, 0)
        remaining_sd = np.maximum(remaining_sd - fd, 0)

    df = pd.DataFrame(exposures, index=group.index)
    return df


def categorise_time_since_vaccination(vacc_data: pd.DataFrame) -> pd.DataFrame:
    data = vacc_data.copy()
    data[DOSE_COLUMNS] = data[DOSE_COLUMNS].fillna(0)
    data = data.sort_values(["ReportCountry", "TargetGroup", "year_week"])

    result = data.copy()

    # Collect all categorised dataframes to join at once (avoids fragmentation)
    categorised_dfs = []
    for _, group in data.groupby(["ReportCountry", "TargetGroup"], group_keys=False):
        categorised = _categorise_group(group)
        categorised_dfs.append(categorised)

    # Concatenate all categorised columns at once
    all_categorised = pd.concat(categorised_dfs, axis=0)
    result = pd.concat([result, all_categorised], axis=1)

    return result
