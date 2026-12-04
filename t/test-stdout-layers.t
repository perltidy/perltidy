# Test that writing to standard output does not change the caller's STDOUT
# (git #225): its layers must be unchanged after perltidy returns, the
# output must stay in order, and -html must not close it.
use strict;
use warnings;
use File::Temp qw( tempdir );
use Test::More;
use Perl::Tidy;

plan tests => 4;

my $dir    = tempdir( CLEANUP => 1 );
my $bytes  = "caf\xc3\xa9";
my $source = "my \$s=\"$bytes\";\n";

# Run some code with STDOUT sent to a file, and return what the file got
# and the layers of STDOUT before and after the code
sub with_stdout_to_file {
    my ($code) = @_;
    my $file = "$dir/stdout.txt";
    open( my $saved_stdout, '>&', \*STDOUT ) or die "cannot dup STDOUT: $!\n";
    open( STDOUT,           '>',  $file ) or die "cannot write '$file': $!\n";
    binmode(STDOUT);
    my @layers_before = PerlIO::get_layers(*STDOUT);
    $code->();
    my @layers_after = PerlIO::get_layers(*STDOUT);
    my $is_open      = defined( fileno(STDOUT) );
    close(STDOUT);
    open( STDOUT, '>&', $saved_stdout ) or die "cannot restore STDOUT: $!\n";
    open( my $fh, '<',  $file )         or die "cannot read '$file': $!\n";
    binmode($fh);
    local $/ = undef;
    my $text = <$fh>;
    close($fh);
    return ( $text, "@layers_before", "@layers_after", $is_open );
}

my ( $text, $layers_before, $layers_after ) = with_stdout_to_file(
    sub {
        print "before: $bytes\n";
        Perl::Tidy::perltidy(
            argv   => '-npro -nmem -st',
            source => \$source,
        );
        print "after: $bytes\n";
    }
);
is( $layers_after, $layers_before, '-st: layers of STDOUT unchanged' );
is(
    $text,
    "before: $bytes\nmy \$s = \"$bytes\";\nafter: $bytes\n",
    '-st: output in order and encoded once'
);

my $is_open;
( $text, $layers_before, $layers_after, $is_open ) = with_stdout_to_file(
    sub {
        Perl::Tidy::perltidy(
            argv   => '-npro -nmem -html -pre -st',
            source => \$source,
        );
        print "after html\n";
    }
);
ok( $is_open, '-html -st: STDOUT still open' );
like( $text, qr/after html\n\z/, '-html -st: later output written' );
