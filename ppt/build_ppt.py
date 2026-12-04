# -*- coding: utf-8 -*-
"""生成 10 分钟答辩 PPT（16:9，深色科技风）。"""
from pathlib import Path
from pptx import Presentation
from pptx.util import Inches, Pt, Emu
from pptx.dml.color import RGBColor
from pptx.enum.text import PP_ALIGN, MSO_ANCHOR
from pptx.enum.shapes import MSO_SHAPE
from PIL import Image
from pptx.oxml.ns import qn

ROOT = Path(__file__).resolve().parents[1]
FIG = ROOT / "figures"
OUT = ROOT / "ppt" / "2451316-车险定价与风险分层-答辩.pptx"

# palette
BG = RGBColor(0x0B, 0x16, 0x22)
PANEL = RGBColor(0x12, 0x25, 0x36)
PANEL2 = RGBColor(0x16, 0x32, 0x46)
ACCENT = RGBColor(0x2A, 0xD4, 0xC8)
ACCENT2 = RGBColor(0xF2, 0xB8, 0x4B)
WHITE = RGBColor(0xF5, 0xFA, 0xFC)
MUTED = RGBColor(0x8F, 0xA6, 0xB2)
LINE = RGBColor(0x2C, 0x4A, 0x5C)
RED = RGBColor(0xE8, 0x6A, 0x5D)
FONT_T = "Microsoft YaHei"
FONT_B = "Microsoft YaHei"
FONT_M = "Consolas"

SW, SH = 13.333, 7.5
prs = Presentation()
prs.slide_width = Inches(SW)
prs.slide_height = Inches(SH)


def _set_font(run, name, size=None, bold=None, color=None):
    run.font.name = name
    rPr = run._r.get_or_add_rPr()
    ea = rPr.find(qn("a:ea"))
    if ea is None:
        ea = rPr.makeelement(qn("a:ea"), {})
        rPr.append(ea)
    ea.set("typeface", name)
    if size is not None:
        run.font.size = Pt(size)
    if bold is not None:
        run.font.bold = bold
    if color is not None:
        run.font.color.rgb = color


def add_bg(slide):
    bg = slide.background.fill
    bg.solid()
    bg.fore_color.rgb = BG


def rect(slide, x, y, w, h, fill=PANEL, line=None, line_w=0.75, shape=MSO_SHAPE.RECTANGLE):
    s = slide.shapes.add_shape(shape, Inches(x), Inches(y), Inches(w), Inches(h))
    s.fill.solid()
    s.fill.fore_color.rgb = fill
    if line is None:
        s.line.fill.background()
    else:
        s.line.color.rgb = line
        s.line.width = Pt(line_w)
    s.shadow.inherit = False
    return s


def line(slide, x1, y1, x2, y2, color=LINE, width=1.0):
    from pptx.enum.shapes import MSO_CONNECTOR
    ln = slide.shapes.add_connector(MSO_CONNECTOR.STRAIGHT, Inches(x1), Inches(y1), Inches(x2), Inches(y2))
    ln.line.color.rgb = color
    ln.line.width = Pt(width)
    return ln


def text(slide, s, x, y, w, h, size=16, color=WHITE, bold=False, font=FONT_B,
         align=PP_ALIGN.LEFT, anchor=MSO_ANCHOR.TOP, spacing=1.15, margins=(0.02, 0.02, 0.02, 0.02)):
    tb = slide.shapes.add_textbox(Inches(x), Inches(y), Inches(w), Inches(h))
    tf = tb.text_frame
    tf.clear()
    tf.word_wrap = True
    tf.vertical_anchor = anchor
    tf.margin_left = Inches(margins[0]); tf.margin_right = Inches(margins[1])
    tf.margin_top = Inches(margins[2]); tf.margin_bottom = Inches(margins[3])
    lines = s.split("\n")
    for i, ln in enumerate(lines):
        p = tf.paragraphs[0] if i == 0 else tf.add_paragraph()
        p.alignment = align
        p.line_spacing = spacing
        p.space_after = Pt(0)
        r = p.add_run()
        r.text = ln
        _set_font(r, font, size, bold, color)
    return tb


def label(slide, s, x, y, w=2.6, color=ACCENT):
    text(slide, s.upper(), x, y, w, 0.24, 10, color, True, FONT_M, spacing=1.0)


def big(slide, s, x, y, w, h, size=36, color=ACCENT):
    text(slide, s, x, y, w, h, size, color, True, FONT_T, spacing=0.95)


def footer(slide, idx):
    line(slide, 0.7, 7.06, 12.63, 7.06, LINE, 0.6)
    text(slide, "2451316 / 车险定价与风险分层", 0.7, 7.12, 5.6, 0.22, 9, MUTED, False, FONT_M)
    text(slide, f"{idx:02d}", 12.0, 7.12, 0.6, 0.22, 9, MUTED, True, FONT_M, PP_ALIGN.RIGHT)


def title_block(slide, kicker, title, subtitle=None):
    add_bg(slide)
    line(slide, 0, 0.0, SW, 0.0, ACCENT, 2.0)
    label(slide, kicker, 0.7, 0.45, 6.0)
    text(slide, title, 0.7, 0.78, 11.9, 1.15, 30, WHITE, True, FONT_T, spacing=1.0)
    if subtitle:
        text(slide, subtitle, 0.7, 1.86, 11.9, 0.5, 13, MUTED, False, FONT_B)


def image_card(slide, path, x, y, w, h, caption=None):
    # white image panel
    rect(slide, x, y, w, h, RGBColor(0xFF, 0xFF, 0xFF), None)
    with Image.open(path) as im:
        iw, ih = im.size
    ratio = iw / ih
    pad = 0.08
    avail_w = w - 2 * pad
    avail_h = h - 2 * pad - (0.32 if caption else 0)
    if avail_w / avail_h > ratio:
        ih2 = avail_h; iw2 = ih2 * ratio
    else:
        iw2 = avail_w; ih2 = iw2 / ratio
    px = x + (w - iw2) / 2
    py = y + pad + (avail_h - ih2) / 2
    slide.shapes.add_picture(str(path), Inches(px), Inches(py), Inches(iw2), Inches(ih2))
    if caption:
        text(slide, caption, x + 0.08, y + h - 0.36, w - 0.16, 0.26, 9, RGBColor(0x33, 0x33, 0x33), False, FONT_B, PP_ALIGN.CENTER)


def pill(slide, s, x, y, w, color=ACCENT):
    rect(slide, x, y, w, 0.34, PANEL2, color, 0.8)
    text(slide, s, x + 0.08, y + 0.04, w - 0.16, 0.24, 9.5, color, True, FONT_B, PP_ALIGN.CENTER)


def notes(slide, s):
    slide.notes_slide.notes_text_frame.text = s


# ============================================================
# 1 封面
# ============================================================
s = prs.slides.add_slide(prs.slide_layouts[6])
add_bg(s); line(s, 0, 0, SW, 0, ACCENT, 2)
label(s, "STATISTICAL MODELING / FINAL PROJECT", 0.8, 0.55, 7.0)
text(s, "车险定价\n与风险分层", 0.8, 1.15, 7.4, 2.0, 43, WHITE, True, FONT_T, spacing=0.98)
text(s, "从“一个 Gini”到“频率 × 强度 × 尾部 × 动作”", 0.85, 3.45, 8.8, 0.5, 17, ACCENT, False, FONT_B)
line(s, 0.85, 4.18, 6.8, 4.18, LINE, 0.8)
text(s, "闻家陆  2451316", 0.85, 4.42, 5.0, 0.4, 15, WHITE, True)
text(s, "同济大学 软件学院  网络软件与智能方向", 0.85, 4.88, 7.2, 0.35, 12, MUTED)
text(s, "《统计分析与建模》课程期末项目  ·  2026 年 12 月", 0.85, 5.32, 7.6, 0.35, 11, MUTED)
text(s, "github.com/wenjialu727/2451316-CarInsuranceRisk", 0.85, 6.42, 8.6, 0.3, 11, ACCENT, False, FONT_M)
# 右侧抽象风险条
for i, h in enumerate([0.55, 0.9, 1.25, 1.7, 2.5]):
    c = ACCENT if i < 4 else ACCENT2
    rect(s, 9.55 + i * 0.55, 6.0 - h, 0.32, h, c, None)
text(s, "A  →  E", 9.45, 6.15, 2.9, 0.3, 11, MUTED, False, FONT_M, PP_ALIGN.CENTER)
notes(s, "开场：这个项目不是把一个小概率事件预测得更准，而是把频率、强度、尾部、动作放在同一条链路上。")
footer(s, 1)

# ============================================================
# 2 三个问题
# ============================================================
s = prs.slides.add_slide(prs.slide_layouts[6])
title_block(s, "01 / WHY", "车险定价不是一个“预测题”", "一张保单，要同时回答三个不同的问题")
cols = [
    ("频率", "一年出险几次？", "零膨胀 + 过离散\nNB 处理未观测异质性", ACCENT),
    ("强度", "每次赔多少？", "右偏 + 厚尾\nGamma 给出条件均值", ACCENT2),
    ("尾部", "极端赔款谁承担？", "测试 raw/win = 2.190\n一个 load 解决不了", RED),
]
for i, (k, q, d, c) in enumerate(cols):
    x = 0.8 + i * 4.05
    rect(s, x, 2.55, 3.75, 3.15, PANEL, LINE)
    label(s, f"0{i+1} / {k}", x + 0.25, 2.78, 2.4, c)
    text(s, q, x + 0.25, 3.12, 3.25, 0.65, 17, WHITE, True)
    text(s, d, x + 0.25, 3.95, 3.25, 1.4, 11.5, MUTED, False, FONT_B, spacing=1.25)
text(s, "很多项目只报一个 Gini：它回答不了“谁该复核、尾部够不够、概率准不准”。", 0.8, 6.05, 11.7, 0.45, 13, ACCENT, False, FONT_B)
notes(s, "三个问题对应三个模型角色；Gini 只回答排序，不回答校准和尾部。")
footer(s, 2)

# ============================================================
# 3 数据口径
# ============================================================
s = prs.slides.add_slide(prs.slide_layouts[6])
title_block(s, "02 / DATA AUDIT", "先拆口径，再谈模型", "全量 678,013 张保单；样本 99,979 张；8.58 MB")
# 三个口径盒子
boxes = [("报案", "claim_occurred", "入口"), ("已决", "ClaimNb", "结果"), ("金额", "ClaimAmount", "大小")]
for i, (a, b, c) in enumerate(boxes):
    x = 0.8 + i * 3.75
    rect(s, x, 2.45, 3.2, 1.15, PANEL, LINE)
    text(s, a, x + 0.18, 2.56, 1.0, 0.35, 15, WHITE, True)
    text(s, b, x + 0.18, 2.95, 2.6, 0.3, 10, ACCENT, False, FONT_M)
    text(s, c, x + 2.4, 2.6, 0.55, 0.25, 9, MUTED, False, FONT_M, PP_ALIGN.RIGHT)
    if i < 2:
        text(s, "→", x + 3.28, 2.78, 0.36, 0.3, 14, ACCENT2, True, FONT_M, PP_ALIGN.CENTER)
big(s, "26.8%", 0.8, 4.08, 2.2, 0.9, 38, ACCENT2)
text(s, "的报案保单没有已决记录\n（9,116 / 34,060）", 3.0, 4.08, 4.2, 0.9, 13, WHITE, False, spacing=1.2)
text(s, "如果直接把 ClaimNb > 0 当“出险”，频率会被系统性高估。", 0.8, 5.25, 11.7, 0.4, 13, ACCENT, False)
text(s, "所以：定价频率用 paid_claim_n；分类用 claim_occurred；金额用 99% 缩尾 ClaimAmount_win。", 0.8, 5.7, 11.7, 0.45, 11.5, MUTED, False, spacing=1.15)
notes(s, "这是项目最重要的数据工作。先讲 26.8% 这个数，再讲三个变量各自的用途。")
footer(s, 3)

# ============================================================
# 4 技术路线
# ============================================================
s = prs.slides.add_slide(prs.slide_layouts[6])
title_block(s, "03 / PIPELINE", "两条腿 + 一条尾巴", "频率×强度做主体；Tweedie 做对照；tail stress 单独看")
steps = [
    ("01", "频率", "NB GLM\noffset(log Exposure)"),
    ("02", "强度", "Gamma GLM\n99% winsor"),
    ("03", "纯保费", "复合 NB×Gamma\nvs Tweedie"),
    ("04", "校准", "OOF 十分位\nbody / raw 双口径"),
    ("05", "动作", "A–E 频率五档\n核保动作"),
]
for i, (n, h, d) in enumerate(steps):
    x = 0.65 + i * 2.5
    rect(s, x, 2.55, 2.15, 2.2, PANEL if i < 4 else PANEL2, ACCENT if i == 4 else LINE, 0.9)
    text(s, n, x + 0.15, 2.7, 0.5, 0.25, 9, MUTED, True, FONT_M)
    text(s, h, x + 0.15, 3.02, 1.75, 0.35, 16, WHITE, True)
    text(s, d, x + 0.15, 3.55, 1.85, 0.95, 10, MUTED, False, FONT_B, spacing=1.25)
    if i < 4:
        text(s, "→", x + 2.18, 3.32, 0.3, 0.3, 13, ACCENT2, True, FONT_M, PP_ALIGN.CENTER)
text(s, "评估顺序：OOF 排序  →  十分位校准  →  尾部覆盖  →  重复 CV", 0.7, 5.35, 11.8, 0.4, 12.5, ACCENT2, True, FONT_M)
text(s, "不为“看起来先进”保留复杂模型：GAM、交互、Tweedie 都没有稳定增益。", 0.7, 5.95, 11.8, 0.4, 12, MUTED, False)
notes(s, "把链路讲成流水线：每一步的输出都是下一步的输入；评估和建模分开。")
footer(s, 4)

# ============================================================
# 5 频率与强度
# ============================================================
s = prs.slides.add_slide(prs.slide_layouts[6])
title_block(s, "04 / MODEL RESULTS", "频率与强度：可解释模型胜出", "NB 与 Gamma 不是最花哨的，但在预先规则下最稳")
# left metrics
big(s, "0.2862", 0.75, 2.35, 2.2, 0.55, 30, ACCENT)
text(s, "NB 频率 / 测试曝光加权 Gini", 0.8, 2.95, 2.8, 0.3, 10, MUTED)
text(s, "Poisson 0.2868  ·  GAM-NB 0.2859  ·  NB 交互 0.2777", 0.8, 3.3, 4.5, 0.45, 9.5, MUTED, False, FONT_M, spacing=1.2)
big(s, "1,259.7", 0.75, 4.0, 2.4, 0.55, 30, ACCENT2)
text(s, "Gamma 强度 / 测试 MAE（元）", 0.8, 4.6, 2.8, 0.3, 10, MUTED)
text(s, "log-normal 1,316.2  ·  GAM-Gamma 1,301.6", 0.8, 4.95, 4.2, 0.4, 9.5, MUTED, False, FONT_M)
text(s, "结论：offset 与 NB 是有效改进；\n复杂化没有带来稳定增益。", 0.8, 5.85, 4.4, 0.8, 12, WHITE, True, spacing=1.2)
image_card(s, FIG / "15_coef_forest.png", 5.55, 2.2, 6.95, 4.15, "图：奖惩系数是最强信号；多数 Area / VehPower 置信区间跨 1")
notes(s, "频率 Gini 0.2862 vs Poisson 0.2868，差距很小；强度 Gamma 在 MAE 规则下胜出。系数森林图说明奖惩系数最强，但单因子不要过度解释。")
footer(s, 5)

# ============================================================
# 6 纯保费
# ============================================================
s = prs.slides.add_slide(prs.slide_layouts[6])
title_block(s, "05 / PURE PREMIUM", "单次测试 0.469，OOF 只有 0.297", "高 Gini 可能来自少数极端赔款，而不是稳定排序")
big(s, "0.4689", 0.75, 2.3, 2.5, 0.6, 32, ACCENT)
text(s, "组合 / 测试 raw Gini（保单等权）", 0.8, 2.95, 3.4, 0.3, 10, MUTED)
big(s, "0.2975", 4.3, 2.3, 2.2, 0.6, 32, ACCENT2)
text(s, "组合 / OOF raw Gini", 4.35, 2.95, 2.4, 0.3, 10, MUTED)
text(s, "Tweedie 缩尾 0.4535 / 原始 0.4410，均低于组合；p=1.2 最优也只有 0.4419。", 0.8, 3.63, 5.7, 0.75, 10.5, MUTED, False, spacing=1.2)
text(s, "所以主模型保留复合 NB×Gamma：\n不是更复杂，而是诊断更清楚。", 0.8, 4.65, 5.5, 0.75, 13, WHITE, True, spacing=1.2)
text(s, "OOF 比测试低，是正常的：五折把“难样本”都算进来。", 0.8, 5.75, 5.7, 0.4, 10.5, ACCENT, False)
image_card(s, FIG / "10_lorenz.png", 6.65, 2.15, 5.95, 4.35, "Lorenz：高风险段才拉开；0.47 不能当常态")
notes(s, "先让观众看到 0.469 和 0.297 的落差；解释单次测试受极端赔款影响。Tweedie 没有更好，所以不替换。")
footer(s, 6)

# ============================================================
# 7 校准
# ============================================================
s = prs.slides.add_slide(prs.slide_layouts[6])
title_block(s, "06 / CALIBRATION", "主体可以校准，尾部不行", "这是项目最想讲清楚的一条边界")
big(s, "1.006", 0.75, 2.35, 2.2, 0.55, 30, ACCENT)
text(s, "主体 OOF 十分位总量比", 0.8, 2.95, 3.0, 0.3, 10, MUTED)
big(s, "0.670", 0.75, 4.0, 2.2, 0.55, 30, RED)
text(s, "测试集原始覆盖（全样本 load 1.497）", 0.8, 4.6, 3.4, 0.3, 10, MUTED)
text(s, "×1.35 后 0.904；训练 load 1.196 下只有 0.535。\n第 10 档预测 530.8 / 实际 1,661.9 = 0.319。", 0.8, 5.1, 4.8, 0.8, 10.5, MUTED, False, spacing=1.2)
text(s, "主体纯保费可以用于定价；尾部必须交给再保/资本，\n不能靠一个全局 load 解决。", 0.8, 6.05, 4.8, 0.8, 11.5, ACCENT2, True, spacing=1.2)
image_card(s, FIG / "13_body_calibration.png", 5.55, 2.15, 6.95, 4.35, "主体纯保费 OOF 十分位：预测 vs 实际，总量比 1.006")
notes(s, "主体校准 1.006；尾部 0.670，×1.35 才 0.904，还是不足。强调不要把 0.904 说成尾部已解决。")
footer(s, 7)

# ============================================================
# 8 分层
# ============================================================
s = prs.slides.add_slide(prs.slide_layouts[6])
title_block(s, "07 / RISK TIERS", "A–E 五档：E 档占赔付 44%", "频率分层严格单调；档位只做动作，不做费率乘数")
big(s, "5.82×", 0.75, 2.25, 2.1, 0.6, 32, ACCENT2)
text(s, "OOF 实际赔款 E/A", 0.8, 2.9, 2.4, 0.3, 10, MUTED)
text(s, "84.0 → 108.9 → 137.8 → 160.8 → 489.1 元/保单年", 0.8, 3.35, 4.9, 0.4, 10, MUTED, False, FONT_M)
text(s, "测试集 E/A 11.99，E 占 53.7%：尾部更重，OOF 更可信。", 0.8, 3.95, 5.2, 0.45, 10.5, MUTED, False, spacing=1.2)
text(s, "A 标准/续保折扣   B 标准   C 常规核保\nD 加强核保/免赔额   E 人工复核/高加载", 0.8, 4.85, 5.2, 0.8, 11.5, WHITE, False, spacing=1.3)
image_card(s, FIG / "14_tier_v2.png", 5.6, 2.1, 6.9, 4.4, "频率五档：预测纯保费与实际主体赔款（OOF）")
notes(s, "这一页说明分层的业务含义：预测纯保费 E/A 只有 4.6 倍，实际 5.82 倍，尾部压缩仍在；所以档位只做动作。")
footer(s, 8)

# ============================================================
# 9 原型
# ============================================================
s = prs.slides.add_slide(prs.slide_layouts[6])
title_block(s, "08 / PROTOTYPE", "从模型到报价：一张工作单", "输入保单 → 频率/强度 → 纯保费 → 档位动作")
image_card(s, FIG / "ui_quote.png", 0.7, 2.2, 6.7, 4.45, "Shiny 报价模拟页（v2）")
steps = [
    ("01", "输入", "地区、品牌、燃料、车龄、驾龄、奖惩、密度"),
    ("02", "预测", "频率 × 强度 = 主体纯保费"),
    ("03", "动作", "A–E 档 + 核保建议；尾部附加单独展示"),
]
for i, (n, h, d) in enumerate(steps):
    y = 2.3 + i * 1.35
    text(s, n, 7.75, y, 0.5, 0.25, 9, ACCENT, True, FONT_M)
    text(s, h, 8.2, y - 0.03, 1.0, 0.3, 14, WHITE, True)
    text(s, d, 9.1, y - 0.03, 3.4, 0.65, 9.5, MUTED, False, spacing=1.2)
notes(s, "演示报价页：默认保单 frequency 0.038、severity 1,179、纯保费 67 元、A 档。强调这是纯保费演示，不是可售费率。")
footer(s, 9)

# ============================================================
# 10 创新与边界
# ============================================================
s = prs.slides.add_slide(prs.slide_layouts[6])
title_block(s, "09 / WHAT IS NEW", "创新不在模型，而在“可审计”", "五件事让这个项目比“跑一个 Gini”多走了一步")
items = [
    ("01", "口径审计", "报案/已决/金额拆开；26.8% 无已决记录"),
    ("02", "双口径", "body 缩尾定价 / raw 原始看尾部"),
    ("03", "OOF + 重复 CV", "不把单次 0.469 当稳定结论"),
    ("04", "频率分层", "A–E 严格单调；档位只做动作"),
    ("05", "可复现原型", "R 脚本 + CSV + Shiny，可跑可点"),
]
for i, (n, h, d) in enumerate(items):
    y = 2.15 + i * 0.86
    text(s, n, 0.8, y, 0.5, 0.25, 9, ACCENT, True, FONT_M)
    text(s, h, 1.35, y - 0.02, 1.6, 0.3, 13, WHITE, True)
    text(s, d, 3.05, y - 0.02, 6.3, 0.35, 9.8, MUTED, False)
rect(s, 9.55, 2.15, 2.95, 3.9, PANEL, LINE)
text(s, "边界", 9.8, 2.35, 2.3, 0.3, 13, ACCENT2, True)
text(s, "单一法国数据\n无费用/监管\n分类 AUC 0.634\n尾部覆盖不足\n观察性数据 ≠ 因果", 9.8, 2.85, 2.4, 2.7, 9.5, WHITE, False, spacing=1.25)
notes(s, "创新点不是“用了复杂模型”，而是口径、双口径、OOF、分层、原型。右侧边界要主动说，显示诚实。")
footer(s, 10)

# ============================================================
# 11 过程与 AI
# ============================================================
s = prs.slides.add_slide(prs.slide_layouts[6])
title_block(s, "10 / PROCESS", "过程管理：每个数字都能回到脚本", "个人独立完成；ADR + 运行日志 + Git 记录")
phases = [("10 月下", "立项/口径", "数据字典、ADR-0001/0002"), ("11 月上", "基线", "Poisson/Gamma/logistic"),
          ("11 月下", "v2 评估", "OOF、body/raw、tail"), ("12 月", "交付", "报告/PPT/视频/仓库")]
for i, (t, h, d) in enumerate(phases):
    x = 0.7 + i * 3.1
    text(s, t, x, 2.2, 2.6, 0.25, 9, ACCENT, True, FONT_M)
    text(s, h, x, 2.5, 2.6, 0.35, 15, WHITE, True)
    text(s, d, x, 2.95, 2.7, 0.55, 9.5, MUTED, False, spacing=1.2)
    text(s, "●", x, 3.65, 0.2, 0.2, 10, ACCENT, True)
    if i < 3:
        line(s, x + 0.2, 3.74, x + 3.0, 3.74, LINE, 0.8)
text(s, "AI 使用：对话式助手 + 编程助手，用于检索、代码骨架、调试、文档草稿；\n所有数据/拟合/指标在本地 R 4.6.1 完成，关键数字逐项对照 CSV。", 0.8, 4.55, 11.7, 0.8, 11, MUTED, False, spacing=1.25)
text(s, "AI 生成代码出现过变量作用域/口径混用问题，靠运行日志与冒烟测试修正。", 0.8, 5.45, 11.7, 0.4, 10.5, ACCENT2, False)
notes(s, "团队部分：个人项目，不虚构组员。过程证据：脚本、ADR、日志、Git。AI 使用要主动说风险与复核。")
footer(s, 11)

# ============================================================
# 12 结论
# ============================================================
s = prs.slides.add_slide(prs.slide_layouts[6])
title_block(s, "11 / TAKEAWAYS", "三个边界，比一个漂亮数字更重要", "")
rows = [
    ("01", "主体可以校准", "OOF 1.006；测试第 10 档 0.967", ACCENT),
    ("02", "尾部不能靠一个 load", "0.670 → ×1.35 0.904，仍不足", ACCENT2),
    ("03", "分类只能帮复核", "AUC 0.634；Top5 精确率 12.5%", RED),
]
for i, (n, h, d, c) in enumerate(rows):
    y = 2.15 + i * 1.35
    text(s, n, 0.8, y, 0.5, 0.3, 10, c, True, FONT_M)
    text(s, h, 1.4, y - 0.05, 4.2, 0.4, 18, WHITE, True)
    text(s, d, 5.9, y - 0.02, 6.5, 0.4, 11.5, MUTED, False)
text(s, "下一步：EVT/再保 + 全候选重复 CV + 影子运行。\n先把边界说清楚，再谈上线。", 0.8, 6.15, 11.8, 0.75, 12.5, ACCENT, True, spacing=1.25)
notes(s, "收束：主体、尾部、分类三条边界；下一步不是再加模型，而是补尾部、补 CV、补业务验证。")
footer(s, 12)

# ============================================================
# 13 Q&A
# ============================================================
s = prs.slides.add_slide(prs.slide_layouts[6])
add_bg(s); line(s, 0, 0, SW, 0, ACCENT, 2)
text(s, "Q & A", 0.8, 1.4, 6.0, 0.9, 46, WHITE, True, FONT_T)
text(s, "谢谢；欢迎从口径、尾部、分类业务价值三个角度提问。", 0.85, 2.5, 8.5, 0.5, 14, ACCENT, False)
line(s, 0.85, 3.25, 6.0, 3.25, LINE, 0.8)
text(s, "GitHub", 0.85, 3.55, 2.0, 0.3, 10, MUTED, True, FONT_M)
text(s, "github.com/wenjialu727/2451316-CarInsuranceRisk", 0.85, 3.92, 9.5, 0.35, 12, ACCENT, False, FONT_M)
text(s, "报告 / PPT / 5 分钟视频 / 数据与源码\n均在提交包与仓库中。", 0.85, 4.75, 6.0, 0.8, 11, MUTED, False, spacing=1.25)
# right: big number
big(s, "0.63", 9.0, 4.15, 2.2, 0.8, 42, ACCENT2)
text(s, "AUC 不是全部", 9.1, 5.0, 2.6, 0.3, 10, MUTED, True, FONT_M)
notes(s, "Q&A：准备好回答为什么不用更复杂模型、尾部怎么办、分类能否上线、团队是否为个人。")
footer(s, 13)

OUT.parent.mkdir(parents=True, exist_ok=True)
prs.save(str(OUT))
print("PPTX", OUT, OUT.stat().st_size)
