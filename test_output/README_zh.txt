CTdataQCrPackage：测试工作交付

本目录只保留本轮测试工作流、测试数据与日志、独立预期、QC与评价结果、规则/接口覆盖、标准审计及复现说明。
原package中的实现、metadata表、man帮助文件和既有测试不再随交付包重复提供，也不在英文README逐文件介绍。

阅读顺序：00_summary总览；02_experiments两轮修改/预期/完整QC与评分；03_supplementary两个正补充及负对照；04_tests测试结果；05_standards核验；workflows为本轮新增测试脚本。
详细逐文件说明见README.md；FILE_LIST.txt列交付文件；FILE_MAP.csv说明原完整归档各文件去向。

复现需外部提供原始CTdataQCrPackage源码，固定commit17b6d6f38327d5b3659a509f6ed2f02fdd696f12、version0.0.0.9000；依赖及校验记录见00_summary/package_dependency.json。
安装R依赖readr、jsonlite、writexl、readxl后执行：
Rscript --vanilla RUN_ALL.R ../ctqc-results --package-source /path/to/CTdataQCrPackage
把源码路径换成原package目录；输出目录须为包外新目录或空目录。原package会安装到输出目录的私有library，不修改原源码或交付数据。
加--standards可重新核对官方来源，另需Python3、beautifulsoup4、curl和网络。
只校验交付文件可执行Rscript --vanilla RUN_ALL.R --check-only，不需要指定外部源码。

原有package测试由外部源码读取，仅保留我们执行得到的结果；新增规则用例、137项接口测试、独立注入/评分与标准审计仍在本交付中。
原完整归档保留为历史，当前正式交付不再含package_source。当前测试范围不含dashboard。
