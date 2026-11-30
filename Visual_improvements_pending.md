# Visual Improvements & Terminal Stability Specification: Beating Rust's Compilation Interface

**Document:** `Visual_improvements_pending.md`  
**Status:** Canonical Implementation Specification & Action Plan  
**Target Milestone:** Beat Rust's Compilation Rendering & Terminal UX Standards  
**Governing Documents:** [Vision Document](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai/vision-document.md) (§1, §11, §12, §16, §19), [Visual Grammar v1](file:///Users/air/Documents/seby/projects/Haskell/buildr/docs/visual-grammar-v1.md), [Haskell Engineering Standard](file:///Users/air/Documents/seby/projects/Haskell/buildr/ai/haskell-engineering-standard.md)

---

## 1. Executive Summary & Objective

`buildr`'s primary, non-negotiable objective (§1) is to **provide a compilation rendering better than Rust's or any other current language's, and set the standard for how build progress is shown in a terminal**.

> [!IMPORTANT]
> **"Remember: we have to beat Rust."**  
> Rust's Cargo is beloved because running `cargo build` feels **calm, rock-solid, and readable**. The progress bar stays on a single line, updates quietly in place, and never jerks or scrolls. The human eye rests effortlessly.
>
> In contrast, running `buildr` today feels **chaotic, frantic, and unreadable**. The terminal violently jerks downward 7 to 10 times a second like a runaway receipt printer. You cannot read module names, track progress bars, or see allocations because text is constantly flying off the top of the screen. In the replay demos, the build finishes in a split-second flash before anyone can perceive what happened.
>
> To beat Rust, `buildr` cannot merely provide more data—it must deliver a terminal experience that is **motionless, elegant, butter-smooth, and visually superior**.

---
