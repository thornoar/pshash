## Synopsis

`pshash` is a hash-based format-preserving encryption algorithm, with its primary implementation written in C. Its main purpose is to serve as a deterministic password generator.

In its main mode of operation, the program accepts three arguments:
- the _public key_ $p$;
- the _secret key_ $k$;
- the _source configuration_ $\mathfrak{L}$ (see the corresponding [source configuration section](##source-configurations))

The inputs $p$ and $k$ are parsed as arbitrary-precision integers and reduced modulo $N$, where $N$ is the number of all possible distinct passwords derivable from $\mathfrak{L}$. The public and secret keys are parsed differently. For details, see the [key parsing section](##key-parsing).

Then the keys $p$ and $k$ are used to produce the _selection key_ $k' = E(p, k)$, where $E : [N] \times [N] \to [N]$ is a format-preserving block cipher constructed using a generalized Feistel scheme, using the BLAKE2b keyed hash function as a PRF.

Finally, the selection key $k'$ is used to select a password $h$ from the currently used source configuration: $h = \mathcal{MC}(\mathfrak{L}, k')$, where $\mathcal{MC}$ is a decoding function that makes a password selection based on a key in $[N]$. The program then returns the string $h$.

Apart from this main function, `pshash` offers auxiliary services. In particular, the program exposes every link in the above execution chain as a separate function. It can also encrypt files using the above construction in counter mode. See `pshash --help` for more details.

## Security vulnerabilities
- The security of `pshash` hinges on the secrecy of the secret key $k$. If this key is exposed, all passwords are compromised, and all of them need to be changed.
- The protocol does not include any key expansion, i.e. the user is responsible for choosing a high-entropy secret key. For each source configuration $\mathfrak{L}$, the entropy of the secret key need not be any higher than the entropy of the resulting password, since the key will be reduced modulo the number of possible passwords derivable from $\mathfrak{L}$. It is recommended to use a random key generated with `pshash --gen-key`, which samples a uniform key from the range of the default source configuration.
- The `--clip` flag allows the user to copy the output of `pshash` to the system clipboard. This poses obvious security risks, so use this with caution.

Provided that the secret key is kept secret, the task of recovering it from any number of generated passwords is at least as hard as breaking the BLAKE2b keyed hash function.

## Key Parsing

The public key $p$ can contain the following 42 characters: "%abcdefghijklmnopqrstuvwxyz.-/@#0123456789". Every string consisting of these characters can therefore be considered a number in base 42. When parsing, the first character is the most significant. Note that under this scheme, leading `%` signs lead to equivalent strings: `%%%abc` is parsed the same as `abc`. The empty string is parsed as `0`.

The secret key $k$ can be entered as a regular decimal number, or a _mnemonic incantation._ The `pshash` program specifies 256 commonly used English 2-letter combinations (digrams), like `an` or `ti` or `gr`. A sequence consisting of these digrams can therefore be considered a number in base 256, each combination containing one byte of information. Such a sequence is parsed into a number, with the first digram being the least significant.

## Source Configurations

Different websites have different requirements for the type and number of characters that must be included in the password. Typically, four categories of characters are used: lower-case letters, upper-case letters, special characters, and digits. `pshash` allows the user to specify how many of each category will be included in the password. Such a specification is called a _source configuration,_ and several of them are built in, like the default `long` configuration (8,8,5,4), or the `pin` configuration (0,0,0,4). The user may also specify a custom configuration with the `-n` command-line option. See `pshash --help` for more information. Note that while the keys `p` and `k` are given as positional arguments (or via `stdin`), the source configuration is specified using the `-k` and `-n` flags.

## Configuration Files

`pshash` can read a configuration file that specifies which arguments should be used with which public keys. Each line of the file should follow the format
```
PUBLIC_1, PUBLIC_2, ..., PUBLIC_N : ARGS
```
where `ARGS` is a string containing any command-line arguments to `pshash`, except positional arguments and operation-mode options. See `pshash --help` for more information on the types of arguments accepted by `pshash`. The file is read top-to bottom, and the first line with a matching public key is used to modify the program's behavior with the corresponding `ARGS`. A public key may contain the `*` character which will match any string, so `google.*` matches `google.mail`, `google.123234`, etc. In particular, a single `*` matches any public key.
Note that only one asterisk in a pattern is allowed, otherwise an error is thrown.

The programs ignores all lines in the configuration file that start with `#`, and all blank lines.

## File Encryption

`pshash` allows the user to encrypt files with their private key, $k$, by implementing a stream cipher based on the BLAKE2b keyed hash function. First, encryption generates a random 64-byte nonce $N$ and derives two secret keys $k_1$ and $k_2$ are from $k$ and $N$. Then, a keystream is generated from $k_1$ and $N$.

Suppose the input file contains the plaintext $P$. This plaintext is XORed with the keystream to yield the ciphertext $C$. Finally, $N \parallel C$ is hashed with the key $k_2$ to produce an authentication code $M$. The concatenation $N \parallel C \parallel M$ is written to the output file.
