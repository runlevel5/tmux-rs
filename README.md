<section class="warning">

> [!WARNING]
> This project is alpha quality and has many known bugs. It's written in
> almost entirely unsafe Rust. Don't use it yet unless you're willing to deal
> with frequent crashes.
>
> THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
> WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
> MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
> ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
> WHATSOEVER RESULTING FROM LOSS OF MIND, USE, DATA OR PROFITS, WHETHER
> IN AN ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING
> OUT OF OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.

</section>

# tmux-rs

A rust port of [tmux](https://github.com/tmux/tmux). This is a fork of
[Collin Richards' tmux-rs](https://github.com/richardscollin/tmux-rs), maintained
separately because the upstream project has been inactive for several months.

tmux-rs is currently equivalent to tmux 3.5a: it aims to behave like that release,
plus a number of bug fixes taken from later tmux versions.

## Why?

Why not? This a fun hobby project for me. It's been my gardening for the past year.

Why not just use [zellij](https://zellij.dev/)? I like tmux. I want tmux,
not something else.

## Installation

### Linux

Like `tmux`, it requires `libevent2` and terminfo database (usually packaged with ncurses).

```sh
sudo apt-get install libncurses libevent-dev
cargo install --git https://github.com/runlevel5/tmux-rs
tmux-rs
```

### macOS

```sh
brew install libevent ncurses
cargo install --git https://github.com/runlevel5/tmux-rs
tmux-rs
```
