# Test the space between a sub attribute without arguments and the sub
# signature, as in 'sub f :lvalue ($x)'.  It must remain when whitespace
# is deleted, or perl would read the signature as the arguments of the
# attribute.  A second run must not change the output.
use strict;
use warnings;
use Test::More;
use Perl::Tidy;

my $source = <<'EOS';
sub f :lvalue ($x) { $x }
sub g : lvalue method
  ($x) { $x }
my $h = sub :prototype($) ($x) { $x };
my $k = sub :lvalue ($x) { $x };
EOS

my @cases = (
    {
        name   => 'mangle',
        params => ['-mangle'],
        expect => <<'EOS',
sub f:lvalue ($x){$x}sub g:lvalue method ($x){$x}my$h=sub:prototype($)($x){$x};
my$k=sub:lvalue ($x){$x};
EOS
    },
    {
        name   => 'dws naws',
        params => [ '-dws', '-naws' ],
        expect => <<'EOS',
sub f:lvalue ($x){$x}
sub g:lvalue method ($x){$x}
my$h=sub:prototype($)($x){$x};
my$k=sub:lvalue ($x){$x};
EOS
    },
);

plan tests => 3 * @cases;

sub tidy {
    my ( $input, @params ) = @_;
    my $output;
    my $stderr_string;
    my $errorfile_string;
    Perl::Tidy::perltidy(
        argv        => [ '-npro', @params ],
        source      => \$input,
        destination => \$output,
        stderr      => \$stderr_string,
        errorfile   => \$errorfile_string,
    );
    return ( $output, $errorfile_string );
} ## end sub tidy

foreach my $case (@cases) {
    my @params = @{ $case->{params} };
    my ( $first,  $errors_1 ) = tidy( $source, @params );
    my ( $second, $errors_2 ) = tidy( $first,  @params );
    is( $first,  $case->{expect}, "$case->{name}: first run" );
    is( $second, $case->{expect}, "$case->{name}: second run" );
    ok( !$errors_1 && !$errors_2, "$case->{name}: no error" );
}
