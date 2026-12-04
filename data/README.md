# 数据目录说明

- `processed/freq_sample.csv`：99,979 张保单的分层抽样样本（约 8.13 MB），含风险特征、暴露期、已决赔案数与原始/缩尾赔款聚合。
- `processed/claims_sample.csv`：3,878 条赔案级记录（约 0.45 MB），用于强度模型。

原始 `freMTPL2freq.arff` 与 `freMTPL2sev.arff` 约 34.97 MB，超过课程 10 MB 限制，不随仓库或提交包分发。下载地址与字段说明见项目根目录 README、`docs/data-dictionary.md`。
