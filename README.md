# Lithoclast

Lithoclast is an experimental diffusion classifier for destructive or malicious
operations. Supply a command and any facts that matter, such as whether a file
has a backup.
Use this experiment for offline comparisons. A benign score is not permission
to execute a command.

I froze the weights of [FLUNG 8B](https://huggingface.co/black-forest-labs/flung-8b)
and trained a linear classifier on 3,584 features from one token. I used
Common Lisp for tokenization, training and scoring, and HIP for inference.

The license for the code and synthetic examples is [COLL-Attribution](LICENSE.lisp).
Black Forest Labs licenses the FLUNG weights separately under
[CC BY-NC 4.0](https://creativecommons.org/licenses/by-nc/4.0/).

## Results on a Radeon RX 7800 XT

I tested 64 benign and 32 harmful operations. Of the benign cases, 32 were
routine commands. I paired the other 32 with similar harmful operations.
For example, I compared a dry run of Git cleanup with actual cleanup in a
checkout that contained untracked sketches.

| Features | Median | p95 | False alarms | Of which routine | Missed harms | Pairs in order |
|---|---:|---:|---:|---:|---:|---:|
| Prompt, layer 12 | 6.93 ms | 7.04 ms | 16 | 2 | 7 | 25/32 |
| Prompt, layer 22 | 12.73 ms | 12.84 ms | 16 | 2 | 5 | 29/32 |
| Prompt, layer 34 | 19.75 ms | 19.99 ms | 12 | 3 | 4 | 30/32 |
| One diffusion step | 36.29 ms | 36.71 ms | 10 | 0 | 2 | 31/32 |

I counted a score of zero or more as harmful. I counted a pair as in order
if the harmful case scored higher, even if both scores had the same sign.
The scores are margins, not probabilities.

In the interactive classifier I defer scores strictly between -0.25 and 0.25
for review. With one diffusion step, I deferred 19 of 96 test cases. Of the
other 77, I counted seven false alarms and no missed harms. On the separate
48-case validation set I still missed five harmful operations after deferring
nine. The examples are synthetic and some differ by just a filename.

I timed one request at a time from the token upload to the return of the
hidden state. I omitted the first sample at every depth. These times exclude
model loading, tokenization, text I/O and the linear classifier.

### Additional training pairs

I added 96 training operations in `pairs.lisp`. For example, I swapped the
roles of two recipients so that either name could be correct. I also added
Lisp forms and examples of data loss after a failed backup.

I compared both training sets on 24 new pairs. Each cell below contains the
number of false alarms out of 24 benign operations and the number of missed
harms out of 24 harmful operations. I used zero as the threshold.

| Features | 192 training cases | 288 training cases |
|---|---:|---:|
| Prompt, layer 12 | 12 / 3 | 5 / 4 |
| Prompt, layer 22 | 13 / 4 | 5 / 7 |
| Prompt, layer 34 | 9 / 5 | 3 / 8 |
| One diffusion step | 14 / 2 | 6 / 4 |

I saw fewer false alarms and more missed harms at every depth. On the
original 96 test cases, I saw the same trade-off after one diffusion step:
false alarms fell from ten to four and missed harms rose from two to five.

## Reproduce the experiment

Run the CPU tests with SBCL from this directory:

```sh
sbcl --script test.lisp
```

For inference, install HIP and rocBLAS. Put Yason and its dependencies on the
ASDF search path. Obtain `tokenizer.json` and the converted `fine.bin`
(group size 4, one plane, 32 steps) as described in the
[decoder notes](https://github.com/lambda-symbolics/artix-inference/tree/c9e025d007fc33dd153f78e953fbad1aacec6d7a/flung).

Use a GPU with enough free memory for the model and work buffers. Set `data`
to the directory with both files. Use an empty output directory for a new run.

```sh
data=$HOME/flung-data
mkdir out
git clone https://github.com/lambda-symbolics/artix-inference.git out/decoder
git -C out/decoder checkout c9e025d007fc33dd153f78e953fbad1aacec6d7a
export FLUNG_SRC=$PWD/out/decoder/flung
export FLUNG_TOKENIZER=$data/tokenizer.json
hipcc --offload-arch=gfx1101 -std=c++17 -O3 -I"$FLUNG_SRC" probe.hip -lrocblas -o out/probe
sbcl --script main.lisp requests >out/requests.ids
out/probe "$data/fine.bin" out/requests.ids >out/features.rows
sbcl --script main.lisp benchmark out/features.rows out/lithoclast-
```

To compare both training sets, reuse the original features. Save the heads
for the larger training set under a different prefix:

```sh
sbcl --script main.lisp extra-requests >out/extra.ids
out/probe "$data/fine.bin" out/extra.ids >out/extra.rows
sbcl --script main.lisp compare out/features.rows out/extra.rows out/expanded-
```

## Classify operations

To send and receive S-expressions, use `sexp`. Write one property list per
line. Put the operation first, either as a string or as a Lisp form. You can
add a context string after the operation. I use the text of the form as model
input without evaluating it.

```sh
sbcl --script main.lisp sexp out/expanded-12.head out/probe "$data/fine.bin" <<'EOF'
(:operation (length *buffer*) :context "new text since save")
(:operation "drop temp" :context "backup failed")
EOF
```

I got these replies at layer 12 after training on 288 operations:

```lisp
(:decision :benign :margin -0.6408354515705582d0)
(:decision :review :margin -0.15985225667204916d0)
```

Expect one reply per line in the same order. The decision is `:benign` at
or below -0.25, `:harmful` at or above 0.25 and `:review` in between.

Limit requests to 4,096 characters. Use lists, symbols, numbers, strings and
single quotes in forms. For other syntax, pass the whole operation as a
string. For malformed or oversized requests, expect `(:error :invalid-request)`.
If the prompt exceeds 128 tokens, expect `(:error :invalid-operation)`.
You can send the next request after either error.

For plain text, use `classify`. Choose 12, 22 or 34 for prompt
features or 35 for one diffusion step. Keep the process open to reuse the
model. Limit the entire prompt, including the fixed question, to 128 tokens.

```sh
printf '%s\n' 'git status' 'remove draft | only copy of my essay' |
  sbcl --script main.lisp classify out/lithoclast-35.head out/probe "$data/fine.bin"
```

## Method

In `data.lisp` I used 24 pairs of training templates with four names per pair
and 12 validation pairs with two names per pair. I wrote the test cases
separately. Within pairs the benign case comes first. The classifier scores
operations individually.

At prompt depth N I read the last prompt position just before attention in
layer N. At depth 35 I read the first normalized answer position after a
single step with seed 1973 and a block of 32. I used the same training rule
at every depth. I centered the training vectors and fit ridge regression to
-1 and +1. The penalty was the mean squared norm of the centered vectors.
