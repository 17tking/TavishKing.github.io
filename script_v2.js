  
document.addEventListener('DOMContentLoaded', () => {
  const navbar = document.getElementById('navbar');
  // nav-bar color change effect
  if (navbar) {
    window.addEventListener('scroll', function () {
    console.log('scrolling!');
      if (window.scrollY > 1) {
        navbar.classList.add('scrolled');
      } else {
        navbar.classList.remove('scrolled');
      }
    });
  }


    // last name excel feature
  const name = document.querySelector('.hover-name');
  if (name) {
    name.addEventListener('click', () => {
      name.classList.add('cell-clicked');
      setTimeout(() => {
        name.classList.remove('cell-clicked');
      }, 4000);
    });
  }
});

// Data Visuals Gallery
  (function () {
    const lightbox = document.getElementById('lightbox');
    const lightboxImg = lightbox.querySelector('.lightbox-img');
    const closeBtn = lightbox.querySelector('.lightbox-close');
    let lastFocused = null;

    function openLightbox(img) {
      lastFocused = document.activeElement;
      lightboxImg.src = img.src;
      lightboxImg.alt = img.alt;
      lightbox.hidden = false;
      document.body.style.overflow = 'hidden';
      closeBtn.focus();
    }

    function closeLightbox() {
      lightbox.hidden = true;
      lightboxImg.src = '';
      document.body.style.overflow = '';
      if (lastFocused) lastFocused.focus();
    }

    document.querySelectorAll('.gallery-item').forEach(function (item) {
      item.addEventListener('click', function () {
        openLightbox(item.querySelector('img'));
      });
    });

    closeBtn.addEventListener('click', closeLightbox);

    // Tap/click the dark background to close too
    lightbox.addEventListener('click', function (e) {
      if (e.target === lightbox) closeLightbox();
    });

    document.addEventListener('keydown', function (e) {
      if (e.key === 'Escape' && !lightbox.hidden) closeLightbox();
    });
  })();


// about me animation
const sections = document.querySelectorAll('.section');

const observer = new IntersectionObserver(entries => {
  entries.forEach(entry => {
    if (entry.isIntersecting) {
      entry.target.classList.add('visible');
      observer.unobserve(entry.target);
    }
  });
}, {
  threshold: 0.1
});

sections.forEach(section => {
  observer.observe(section);
});