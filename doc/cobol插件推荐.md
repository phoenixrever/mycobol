结合你目前的开发环境，我建议不要盲目安装一堆插件。你现在主要是 **COBOL + Java + WSL Ubuntu + Git + VS Code**，同时还有本地 AI 编程的需求。

我推荐下面这些，按实用程度排序。

## **1. 必装：开发效率**

[GitLens Commit Graph](https://images.openai.com/static-rsc-4/rkJ00MyaBYqsGqddeKgZCMQ6g7GUC9fg_Lstw22VOtM2FylR04DuSnfx-jcZa9JfEIRikXnzpMZWlHS-FSlyzgYTnWWaUYZ0P5xcXA63Ok9ugeXq6cNyzGFRtJWNL_EMCVTgRmaC14RQKwNlxaeBiPI5pfPsxpXl5voEfWngH5Y?purpose=inline)

**1. GitLens**

强烈推荐

- 查看每行代码最后修改人和时间
- 查看 Git 历史、分支、提交差异
- 对 COBOL 项目尤其有用

Git supercharged · [安装](https://marketplace.visualstudio.com/items?itemName=eamodio.gitlens\&utm_source=chatgpt.com)

[ErrorLens - Visual Studio Marketplace](https://images.openai.com/static-rsc-4/OMBwQTRr-Y3qsR0o3lHaF0EDeo_kj4QA73INOkXobDQYdct4dNIGEup3rkx7NRyJavPqt_u7chirc18KCpMGNvFF3_xQmmA1W26YJJwrWrC31J2o1IbZZXPRzNe8jVCQ4wkFDk60VnsZA9w0VzTgNVQln1_FqeCUxAXP5Hi_w-o?purpose=inline)

**2. Error Lens**

强烈推荐

- 错误直接显示在代码行尾
- 不必一直切换 Problems 面板
- 语法错误更容易发现

[安装](https://marketplace.visualstudio.com/items?itemName=usernamehw.errorlens\&utm_source=chatgpt.com)

[2023你需要使用的最佳VSCode扩展 - 磁石空杯 - 博客园](https://images.openai.com/static-rsc-4/rlakclsH5OqGRwklVb84SZCFVwDwynFd4wshVBCzyVU8RarVibGWMitk79VzL06yzlcp9IKBkXBeCl4S9sng9bAr8SmvXmtQRzj20ApULQPolGk2i2LG0VcmpyuJ-pemyTY7f_tfWMDuN1wBEnu0utcuH3388ka1xKKkayx1qPk?purpose=inline)

**3. Todo Tree**

- 自动收集 TODO、FIXME、BUG
- 大型项目管理待处理事项很方便

[安装](https://marketplace.visualstudio.com/items?itemName=Gruntfuggly.todo-tree\&utm_source=chatgpt.com)

[2023你需要使用的最佳VSCode扩展 - 磁石空杯 - 博客园](https://images.openai.com/static-rsc-4/YFi5NGK0vQVKXi56-7wwlUBZeYW_sNPQ6SDRzWq0NuRnXyhogha2K4ftMO2XIu119wR2N9PdvaMGlJcV_mOaJSrqmgQTtCbrSRo5PSPGv15zYdCTouDgbgJ0sLD_uK1dw6G9Ma2C8fuXVJRtQsuBpuCaHKT0n87cdeuYvCCrPQ0?purpose=inline)

**4. Indent-Rainbow**

- 不同缩进层级显示不同颜色
- 阅读嵌套代码更直观

[安装](https://marketplace.visualstudio.com/items?itemName=oderwat.indent-rainbow\&utm_source=chatgpt.com)

## **2. COBOL 专用**

[Scaling up the audience with IBM Z Open Editor and Wazi Developer 1.2.0 | IBM Z® Open Editor](https://images.openai.com/static-rsc-4/9nMZM8J5nwqZU0VRPB53gssjMtXhsOWPkHDzFIudAsCy7WKrC7xgpFS-irGdWDWaXe1aoHmlLVhUJcrVJhoY9DmGidsSIr_X0inGMtQvGdeS6oKJ16Rx01e5eActaBnCCv5YMORMlgKBROGHaJHNzMVW8ecGm8lI8mfirpW3SHc?purpose=inline)

**5. IBM Z Open Editor**

保留

- COBOL 语法检查
- 变量定义跳转
- Copybook 支持
- 自动补全
- 代码诊断

你已经安装了，建议继续使用。

[官方插件](https://marketplace.visualstudio.com/items?itemName=IBM.zopeneditor\&utm_source=chatgpt.com)

[Provide a CLI profiles manager view · Issue #423 · zowe/zowe-explorer-vscode · GitHub](https://images.openai.com/static-rsc-4/qjaKRF2T77mQQ0r85S1RfJ0e56ctJ2ssKxgCQV1C2afMq1mpgD312Bxgn6Tlmgoj2mY43EnPmnyIjV-QlEaUW1YLGRSAoyE4KqUShQyW2dc76zHUCGL7RtJevEU9d-CoD5aZZ6hmVTi3WoviQVlLalWTKkPiSSzONcKkQRJ32hc?purpose=inline)

**6. Zowe Explorer**

- 连接 IBM Mainframe
- 浏览 MVS Data Sets
- 管理 USS 文件
- 提交和查看 JCL Job

如果以后需要连接公司主机，值得安装。

[安装](https://marketplace.visualstudio.com/items?itemName=Zowe.vscode-extension-for-zowe\&utm_source=chatgpt.com)

注意：不要同时安装多个提供 IBM COBOL 语言服务的插件，可能发生冲突。

[image](https://www.google.com/s2/favicons?domain=https://marketplace.visualstudio.com\&sz=32)

Visual Studio Marketplace+2



## **3. Java 开发**

| 插件                         | 用途               |
| -------------------------- | ---------------- |
| Extension Pack for Java    | Java 开发工具集合      |
| Maven for Java             | Maven 项目管理       |
| Debugger for Java          | Java 断点调试        |
| Spring Boot Extension Pack | 如果开发 Spring Boot |

[Java 插件包](https://marketplace.visualstudio.com/items?itemName=vscjava.vscode-java-pack\&utm_source=chatgpt.com)

## **4. WSL / Git / 文件管理**

| 插件                | 推荐程度 | 用途                |
| ----------------- | ---- | ----------------- |
| Remote - WSL      | 必装   | WSL 开发环境          |
| Prettier          | 推荐   | HTML/CSS/JSON 格式化 |
| YAML              | 推荐   | YAML 语法和格式        |
| Path Intellisense | 推荐   | 文件路径自动补全          |
| vscode-icons      | 可选   | 文件图标美化            |
| Project Manager   | 推荐   | 快速切换项目            |

## **5. AI 编程**

| 插件             | 用途          |
| -------------- | ----------- |
| Continue       | 本地模型、远程模型接入 |
| Claude Code    | AI Agent 编程 |
| GitHub Copilot | 代码补全和 AI 对话 |

你之前有本地 DeepSeek Coder、Qwen 和 Claude Code 的使用需求，可以考虑 Continue，方便接入本地模型。

## **我的最终安装清单**


{
    "indentRainbow.excludedLanguages": [
        "cobol"
    ]
}