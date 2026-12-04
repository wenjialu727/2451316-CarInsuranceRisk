# -*- coding: utf-8 -*-
"""生成 5 分钟以内演示视频：PPT 页面 + Windows 中文旁白。"""
import json
import subprocess
from pathlib import Path
import fitz  # PyMuPDF

ROOT = Path(__file__).resolve().parents[1]
PPT_PDF = ROOT / "ppt" / "2451316-车险定价与风险分层-答辩.pdf"
VID = ROOT / "video"
SLIDES = VID / "slides"
AUDIO = VID / "audio"
OUT = VID / "2451316-车险定价与风险分层-演示.mp4"
FFMPEG = r"C:\Users\wenji\AppData\Local\Microsoft\WinGet\Packages\Gyan.FFmpeg_Microsoft.Winget.Source_8wekyb3d8bbwe\ffmpeg-9.0.2-full_build\bin\ffmpeg.exe"
FFPROBE = str(Path(FFMPEG).with_name("ffprobe.exe"))

SEGMENTS = [
    (1, "大家好，我是闻家陆。这个项目叫车险定价与风险分层。它要回答的不是一个预测题，而是一张保单的频率、强度和尾部风险。"),
    (2, "车险定价要同时回答三个问题：一年出险几次，每次赔多少，极端赔款谁来承担。很多项目只报一个 Gini，但它回答不了校准、尾部与核保动作。"),
    (3, "数据是法国 freMTPL2，全量六十七万八千张保单；课程限制十兆，所以分层抽样到九万九千九百七十九张，八点五八兆。最重要的数据发现是：三万四千零六十张报案保单中，有百分之二十六点八没有已决记录。所以定价频率用已决赔案数，分类用是否报案，金额用缩尾赔款，三个口径不能混。"),
    (4, "技术路线是两条腿加一条尾巴：负二项做频率，伽马做强度，两者相乘得到主体纯保费；Tweedie 做单模型对照；原始赔款单独做尾部压力。评估用样本外、十分位校准和重复五折，不靠一次测试集。"),
    (5, "频率模型保留负二项，测试曝光加权 Gini 零点二八六二，和 Poisson 几乎一样；GAM 和交互没有增益。强度模型保留伽马，测试 MAE 一千二百五十九点七元，log-normal 更差。结论是可解释模型胜出。"),
    (6, "纯保费这里有一个反直觉结果：组合模型在测试集原始目标上 Gini 零点四六八九，但样本外只有零点二九七五。为什么？因为测试集的高 Gini 很大程度来自少数极端赔款，不是稳定排序。Tweedie 也没有更好，所以主模型仍是复合 NB×Gamma。"),
    (7, "校准也要分开看：主体赔款的样本外十分位总量比一点零零六，测试第十档零点九六七，主体可以用于定价。但原始赔款测试覆盖只有零点六七，乘一点三五的附加也只到零点九零四，尾部仍然不足。结论是：主体定价可以，尾部必须交给再保和资本，不能靠一个全局 load。"),
    (8, "频率五档在样本外严格单调：A 档八十四元，B 一百零九，C 一百三十八，D 一百六十一，E 四百八十九元每保单年；E 跟 A 的比是五点八二倍，E 档占全部赔付百分之四十四点四。档位只做动作：A 标准承保，E 人工复核，不做费率乘数。"),
    (9, "这是 Shiny 原型：输入地区、品牌、燃料、车龄、驾龄、奖惩系数，输出频率、强度、纯保费、档位和核保建议。它把数据、模型、动作跑通，虽然还不是生产系统，但审查人可以直接点、直接看。"),
    (10, "这个项目的创新不在模型多复杂，而在可审计：口径审计、body/raw 双口径、样本外加重复五折、频率分层、可复现原型。边界也要说清楚：只有一份法国数据，没有费用和监管，分类 AUC 只有零点六三四，尾部覆盖不足，观察性数据不能做因果。"),
    (11, "过程管理是一个人独立完成，按先口径、再基线、再评估、最后交付推进。证据是脚本、六份 ADR、运行日志和 Git 记录。AI 用于检索、代码骨架、调试和文档草稿；所有数据、拟合、指标都在本地 R 完成，关键数字逐项对照 CSV。AI 代码也出现过变量作用域问题，靠日志和冒烟测试修正。"),
    (12, "最后用三个边界收尾：主体可以校准，尾部不能靠一个 load，分类只能帮复核。下一步是 EVT 或再保、全候选重复五折、影子运行。先把边界说清楚，再谈上线。"),
    (13, "项目报告、PPT、五分钟视频、数据和源码都在提交包与 GitHub 仓库里。谢谢，欢迎提问。"),
]


def run(cmd):
    print(" ".join(str(c) for c in cmd))
    subprocess.run(cmd, check=True)


def main():
    SLIDES.mkdir(parents=True, exist_ok=True)
    AUDIO.mkdir(parents=True, exist_ok=True)
    doc = fitz.open(str(PPT_PDF))
    for i, page in enumerate(doc, 1):
        pix = page.get_pixmap(matrix=fitz.Matrix(2.0, 2.0), alpha=False)
        pix.save(str(SLIDES / f"{i:02d}.png"))
    doc.close()

    for i, text in SEGMENTS:
        (AUDIO / f"seg{i:02d}.txt").write_text(text, encoding="utf-8")
    print("frames and texts ready")

    # 调用 PowerShell 合成中文语音
    ps1 = VID / "make_audio.ps1"
    ps1.write_text(
        "Add-Type -AssemblyName System.Speech\n"
        "$voice = 'Microsoft Huihui'\n"
        "Get-ChildItem (Join-Path $PSScriptRoot 'audio') -Filter 'seg*.txt' | ForEach-Object {\n"
        "  $txt = Get-Content $_.FullName -Raw -Encoding UTF8\n"
        "  $wav = [System.IO.Path]::ChangeExtension($_.FullName, '.wav')\n"
        "  $s = New-Object System.Speech.Synthesis.SpeechSynthesizer\n"
        "  $s.SelectVoice($voice)\n"
        "  $s.Rate = 1\n"
        "  $s.Volume = 100\n"
        "  $s.SetOutputToWaveFile($wav)\n"
        "  $s.Speak($txt)\n"
        "  $s.Dispose()\n"
        "}\n",
        encoding="utf-8",
    )
    run(["pwsh", "-NoProfile", "-ExecutionPolicy", "Bypass", "-File", str(ps1)])
    print("audio ready")

    durations = {}
    for i, _ in SEGMENTS:
        wav = AUDIO / f"seg{i:02d}.wav"
        r = subprocess.run([FFPROBE, "-v", "error", "-show_entries", "format=duration",
                            "-of", "default=noprint_wrappers=1:nokey=1", str(wav)],
                           capture_output=True, text=True, check=True)
        durations[i] = float(r.stdout.strip())
    total = sum(durations.values())
    print("durations", {k: round(v, 1) for k, v in durations.items()}, "total", round(total, 1))
    if total > 295:
        raise SystemExit("旁白总时长超过 295 秒，请缩短文本或提高语速。")

    parts = []
    for i, _ in SEGMENTS:
        frame = SLIDES / f"{i:02d}.png"
        wav = AUDIO / f"seg{i:02d}.wav"
        seg = VID / f"part{i:02d}.mp4"
        dur = durations[i] + 0.12
        run([FFMPEG, "-y", "-loop", "1", "-i", str(frame), "-i", str(wav),
             "-t", f"{dur:.3f}", "-vf", "scale=1920:1080,format=yuv420p",
             "-c:v", "libx264", "-preset", "veryfast", "-crf", "20",
             "-c:a", "aac", "-b:a", "160k", "-shortest", str(seg)])
        parts.append(seg)

    listfile = VID / "concat.txt"
    listfile.write_text("".join(f"file '{p.as_posix()}'\n" for p in parts), encoding="utf-8")
    run([FFMPEG, "-y", "-f", "concat", "-safe", "0", "-i", str(listfile),
         "-c", "copy", "-movflags", "+faststart", str(OUT)])
    print("VIDEO", OUT, OUT.stat().st_size)


if __name__ == "__main__":
    main()
