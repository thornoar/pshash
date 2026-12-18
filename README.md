## Synopsis

`pshash` is a hash-based format-preserving encryption algorithm. Its main purpose is to serve as a deterministic password generator.

In its main mode of operation, the program accepts three arguments:
- the _public key_ $p$;
- the _secret key_ $k$;
- the _source configuration_ $\mathfrak{L}$ (see the corresponding [source configuration section](##source-configurations))

The inputs $p$ and $k$ are parsed as arbitrary-precision integers and reduced modulo $N$, where $N$ is the number of all possible distinct passwords derivable from $\mathfrak{L}$. The public and secret keys are parsed differently. For details, see the [key parsing section](##key-parsing).

Then the keys $p$ and $k$ are used to produce $k' = E(p, k)$, where $E : [N] \times [N] \to [N]$ is a format-preserving block cipher constructed using a Feistel scheme, using the BLAKE2b keyed hash function as PRF.

Finally, the number $k'$ is used to select a password $h$ from the currently used source configuration: $h = \mathcal{MC}(\mathfrak{L}, k')$, where $\mathcal{MC}$ is a decoding function that makes a password selection based on a key in $[N]$. The program then returns the string $h$.

Apart from this main function, `pshash` offers auxiliary services. In particular, the program exposes every link in the above execution chain as a separate function. It can also encrypt files using the above construction in counter mode.

## Key Parsing

The public key $p$ can contain the following 32 characters: "%abcdefghijklmnopqrstuvwxyz.:/@#". Every string consisting of these characters can therefore be considered a number in base 32. When parsing, the first character is the most significant. Note that under this scheme, leading `%` signs lead to equivalent strings: `%%%abc` is parsed the same as `abc`. The empty string is parsed as `0`.

The secret key $k$ can be entered as a regular decimal number, or a _mnemonic incantation._ The `pshash` program specifies 256 commonly used English 2-letter combinations (digrams), like `an` or `ti` or `gr`. A sequence consisting of these combinations can therefore be considered a number in base 256, each combination containing one byte of information. Such a sequence is parsed into a number, with the first digram being the least significant.

## Source Configurations
